package cws

import scala.scalajs._
import scala.scalajs.js.annotation._

import org.scalajs.dom
import org.scalajs.dom.html

import hrf.colmat._

import html._

import util.canvas._

class InfoOverlay(overlay : html.Element) {
    var showing : |[String] = None
    var soonHide : Int = 0
    var soonShow : Int = 0
    var toShow : |[String] = None

    overlay.parentElement.parentElement.style.display = "none"

    overlay.parentElement.parentElement.addEventListener("click", (_ : dom.Event) => hide(), true)

    private var list : $[dom.HTMLTableElement] = $
    private var old : |[dom.HTMLTableElement] = None
    private var children : $[html.Div] = $
    private var prev : $[html.Div] = $

    def show(tableHtml : String) {
        if (showing.has(tableHtml))
            return

        prev = children
        children = $

        showing = |(tableHtml)

        overlay.parentElement.parentElement.style.display = ""

        list = 20.to(100).reverse.%(_ % 2 == 0).$./ { z =>
            val p = dom.document.createElement("div").asInstanceOf[html.Div]
            p.style.position = "absolute"
            p.style.fontSize = "" + z + "%"
            p.style.opacity = "0"
            p.style.height = "100%"
            p.style.overflowY = "hidden"
            p.innerHTML = tableHtml

            overlay.appendChild(p)
            children :+= p

            p.children(0).as[dom.HTMLTableElement].get
        }

        old = None
    }

    // On a narrow popup a long word in a title ("Berserkergang") is wider than the card: shrink
    // that title only. Faction cards keep their sizes.
    private def fitTitles(p : dom.HTMLTableElement) {
        if (p.classList.contains("faction-table").not) {
            val card = p.getBoundingClientRect()
            val l = p.querySelectorAll(".h1")
            0.until(l.length).foreach { i =>
                val h = l(i).as[html.Element].get
                h.style.fontSize = ""
                val range = dom.document.createRange()
                range.selectNodeContents(h)
                val w = range.getBoundingClientRect().width
                // The title may use the whole card, unless there is text beside it
                val room = h.parentElement.as[html.TableCell]./{ c =>
                    val cells = c.parentElement.children
                    if (0.until(cells.length).exists(i => cells(i) != c && cells(i).textContent.trim != ""))
                        c.getBoundingClientRect().width
                    else
                        card.width
                }.|(card.width)
                if (room > 0 && w > room * 0.96)
                    h.style.fontSize = (250 * room * 0.94 / w).toInt + "%"
            }
        }
    }

    // The fixed game title (id "game-title") sits above everything. On small screens it can
    // cover a faction card's name; in that case hide it while the card is showing, so it
    // looks like it is behind the overlay, the same as the map.
    private var titleCheckedFor : |[dom.HTMLTableElement] = None

    private def titleElem = dom.document.getElementById("game-title").as[html.Element]

    private def syncTitle() {
        titleElem.foreach { t =>
            if (showing.none || old.none) {
                titleCheckedFor = None
                t.style.visibility = ""
            }
            else
            if (titleCheckedFor != old) {
                titleCheckedFor = old
                val covers = old.get.querySelector(".h1, .white-border").as[html.Element].exists { h =>
                    val range = dom.document.createRange()
                    range.selectNodeContents(h)
                    val a = range.getBoundingClientRect()
                    val b = t.getBoundingClientRect()
                    a.width > 0 && a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom
                }
                t.style.visibility = covers.?("hidden").|("")
            }
        }
    }

    // Burrowers Beneath's bottom-left Mantle HUD icon sits on a z-index above the map and
    // can cover any popup's text (faction card, hyperlink text popups). Hide it for the
    // duration any popup is showing, the same way the game title is hidden above.
    private def mantleIconElem = dom.document.getElementById("tb-mantle-hud-btn").as[html.Element]

    private def syncMantleIcon() {
        mantleIconElem.foreach(_.style.visibility = showing.any.?("hidden").|(""))
    }

    def hide() {
        showing = None

        titleCheckedFor = None
        titleElem.foreach(_.style.visibility = "")
        mantleIconElem.foreach(_.style.visibility = "")

        overlay.parentElement.parentElement.style.display = "none"

        while (overlay.hasChildNodes())
            overlay.removeChild(overlay.lastChild)

        list = $
        prev = $
        children = $
    }

    def removePrev() {
        prev.foreach { c => overlay.removeChild(c) }
        prev = $
    }

    private def readjust() {
        if (soonHide == 1)
            hide()

        if (soonHide > 1)
            soonHide -= 1

        if (soonShow == 3 && toShow.any) {
            show(toShow.get)
            toShow = None
        }

        if (soonShow == 1) {
            removePrev()
        }

        if (list.any && soonHide == 0) {
            val target = overlay.clientHeight

            val best = list.%(_.clientHeight <= target).starting.|(list.minBy(_.clientHeight))

            if (old.has(best).not || soonShow == 1) {
                old = |(best)

                fitTitles(best)

                list.foreach { p =>
                    if (p == best && soonShow <= 1) {
                        p.parentElement.style.opacity = "1"
                        p.parentElement.style.pointerEvents = ""
                        p.parentElement.style.overflowY = "auto"
                        p.parentElement.style.height = (p.clientHeight <= target).??("100%")
                    }
                    else {
                        p.parentElement.style.opacity = "0"
                        p.parentElement.style.pointerEvents = "none"
                        p.parentElement.style.overflowY = "hidden"
                        p.parentElement.style.height = "100%"
                    }
                }
            }
        }

        if (soonShow > 1)
            soonShow -= 1

        if (soonShow <= 1)
            syncTitle()

        syncMantleIcon()

        dom.window.requestAnimationFrame { _ =>
            readjust()
        }
    }

    readjust()
}

object RitualTrackOverlay {
    var numPlayers : Int = 4
    var markerIndex : Int = 0
    var trackLength : Int = 9
    var ritualHistory : $[String] = $          // faction style strings, in order
    var ritualHistoryCeremony : $[Boolean] = $ // true when that ritual was a Ceremony of Annihilation
    // Tombstalker (TS): indices on the ritual track where pure Death's Head hecatomb rituals occurred (no marker advance)
    var tsPureDHMarkerIndices : $[Int] = $

    // Circle centers as (xPct, yPct) of image dimensions, for each track index
    // Positions derived from pixel clustering of track images (threshold=180).
    // Last entry = Instant Death position.
    // Positions derived from brightness-peak analysis of track images.
    // Upper-row y shifted ~9% below number label so numbers show above glyphs (same as 3p fix).
    // Lower-row y set to orb-body center from analysis (~65%).
    // Last entry = Instant Death ellipse center (x=center of ID text, y=40% to cover text).
    // 3p: top row x equal-spacing (confirmed correct); bottom row x = original near-values +2% right shift.
    // ID: x=90% so right edge touches track edge; y=43% (lowered from 40%).
    val positions3p : $[(Double, Double)] = $(
        (33.8, 47.0), (41.0, 65.0), (48.7, 47.0),
        (56.0, 65.0), (63.6, 47.0), (71.0, 65.0), (90.0, 51.0)
    )
    // 4p: top row x shifted right +2% from first, spacing expanded ~1.5% per gap; y top=53% (confirmed).
    // Bottom row y raised to 76% (was 68%: user confirmed too high by ~1/5-1/6 glyph height).
    // ID x=89% so right edge near track edge.
    val positions4p : $[(Double, Double)] = $(
        (30.5, 53.0), (37.4, 76.0), (43.6, 53.0), (49.3, 76.0),
        (55.8, 53.0), (62.0, 76.0), (69.9, 53.0), (77.7, 76.0), (89.0, 49.0)
    )
    // 5p: circle 1 x shifted right +3% (was at number-label position); circle 1 y raised to top-row level.
    // Bottom row y=72% (was 68%, still a little too high per user).
    // ID x=90% so right edge touches track edge.
    // 5p: strict alternating pattern. Top row (odd glyphs) y=53%, bottom row (even) y=72%.
    // Circle 1 x confirmed correct. Circles 2-10 shifted right +3.2% to give uniform ~6% gap from circle 1.
    val positions5p : $[(Double, Double)] = $(
        (28.0, 53.0), (34.1, 72.0), (40.6, 53.0), (46.6, 72.0),
        (51.9, 53.0), (57.7, 72.0), (63.5, 53.0), (69.9, 72.0),
        (76.1, 53.0), (82.6, 72.0), (90.0, 40.0)
    )

    def positions = numPlayers match {
        case 3 => positions3p
        case 5 => positions5p
        case _ => positions4p
    }

    def trackImageId = "ritual-track-" + numPlayers + "p"
}

// Tombstalker (TS) Cursed Tomes overlay: tracks tome ownership per faction and tome text descriptions (I-XI)
object TSCursedTomesOverlay {
    // Map from faction style to list of (tomeNum, isFaceDown)
    var factionTomes : scala.collection.immutable.Map[String, $[(Int, Boolean)]] = scala.collection.immutable.Map()
    var tomesOnCard : Int = 0

    // Tome text styled like menu/log text: faction-colored unit names, doom/elder-sign
    // colored resource names. Inline HTML lets the row td color attribute act only as the
    // fallback (face-down rows use the parent color via opacity, not by overwriting spans).
    private val P  = """<span class="power">Power</span>"""
    private val P1 = """<span class="power">1 Power</span>"""
    val tomeFactionPowerBlock : String = {
        val curse = """<span class="ability-color">Cursed Tomes</span>""" +
                    """<span class="cost-color"> (Ongoing)</span>""" +
                    """<span class="nt">: When you perform a Ritual of Annihilation you may remove any of your Tomes on your Faction Sheet from the game.</span>"""
        val final_rev = """<span class="ability-color">The Final Revelation</span>""" +
                        """<span class="cost-color"> (Game End)</span>""" +
                        """<span class="nt">: If at the end of the game, if the Instant Death marker has not been reached on the Ritual Track, each player loses 1 Doom for each face-down Tome that they have on their Faction Sheet.</span>"""
        s"""<tr><td style="padding:8px 12px;border-top:1px solid grey;font-size:88%;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">$curse</td></tr>""" +
        s"""<tr><td style="padding:8px 12px;font-size:88%;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">$final_rev</td></tr>"""
    }
    private val TS = """<span class="ts">Tombstalker</span>"""
    private val TH = """<span class="ts">Tomb-Herd</span>"""
    private val DT = """<span class="ts">Deep Tendril</span>"""
    private val DH = """<span class="ts">Death's Head</span>"""
    private val ES = """<span class="es">Elder Sign</span>"""
    private val D  = """<span class="doom">Doom</span>"""
    private val D1 = """<span class="doom">1 Doom</span>"""
    private val RT = """<span class="doom">Ritual Track</span>"""

    val tomeTexts : scala.collection.immutable.Map[Int, String] = scala.collection.immutable.Map(
        1  -> s"Gain $P1. $TS places a $TH at their Controlled Gate if able.",
        2  -> s"Gain $P1. $TS places a $TH at their Controlled Gate if able.",
        3  -> s"Gain $P1. $TS places a $DT at their Controlled Gate if able.",
        4  -> s"Gain $P1. $TS places a $DT at their Controlled Gate if able.",
        5  -> s"Gain $P1. $TS gains $D1.",
        6  -> s"Gain $P1. $TS gains $D1.",
        7  -> s"Gain $P1. $TS gains $DH equal to the number of $TH in play.",
        8  -> s"Gain $P1. $TS gains $DH equal to the number of $TH in play.",
        9  -> s"Gain $P1. $TS gains an $ES.",
        10 -> s"Gain $P1. $TS gains an $ES.",
        11 -> s"Gain $P1. $TS gains $D equal to the $RT marker minus 5."
    )
}

// [v2.4.10] Bubastis Moon placement bitmap.
//
// Per BB rule design and the in-game Moon overlay: when many Earth Cats sit on
// the Moon, their sprites must scatter INSIDE the moon disc — not all over the
// surrounding container. The previous polar-scatter math used 70% of the moon
// image height as its scatter radius, which sent sprite centres beyond the
// image edges and produced "cats spread across the whole screen" behaviour.
//
// Fix 58 (BB v2.4.24, 2026-06-04): rewrite to follow the standard map placement
// pipeline used by GlyphPlacement.scala (findAnother / findStaticGlyphPos). The
// placement bitmap is now PIXEL-1:1 with the displayed moon image — both
// bb-moon-place.webp and bb-moon-h-place.webp are 1024×878 (matching
// bb-moon-high-res.webp), with the magenta disc painted at the SAME center and
// radius as the visible moon disc on bb-moon-high-res.webp (center (515, 440),
// radius ≈ 363 — about 93% of the 391-pixel disc radius, leaving ~7% inset for
// sprite half-height). sample() returns RAW PIXEL COORDINATES on that bitmap.
// The overlay rendering converts those pixel coords into CSS percentages of
// the displayed moon image dimensions (1024×878) — no normalize-then-stretch
// detour, no fixed disc-rectangle constants. This is exactly how map glyph
// placement works (sample placement bitmap, emit pixel coords, convert to
// drawing coords once at render time).
//
// Propagated to HB (2026-07-23): the HB build still shipped the OLD map-shaped
// placement bitmaps (894×1791 / 1791×894) plus a rectangular-stretch model
// (fractions mapped onto a 76%×89% rectangle around the image center), which
// pushed large sprites off the visible moon disc. This is the same disc-aligned
// pixel-precise fix already approved and live on BB, brought forward per the
// build-order propagation rule.
//
// Magenta = (255, 0, 255). Verified distinct from every Earth and Library
// region colour in EarthRegionPalette / RegionPalette.
object MoonPlacement {
    private var pointsHorizontal : scala.Option[Array[(Double, Double)]] = scala.None
    private var pointsVertical   : scala.Option[Array[(Double, Double)]] = scala.None

    // Native dimensions of the moon image (bb-moon-high-res.webp). Both
    // placement bitmaps are sized to match these dimensions exactly so each
    // magenta pixel coordinate maps 1:1 onto the rendered moon image.
    val moonImageW : Int = 1024
    val moonImageH : Int = 878

    private def sample(assetId : String) : Array[(Double, Double)] = {
        val img = dom.document.getElementById(assetId).asInstanceOf[html.Image]
        if (img == null || img.width == 0 || img.height == 0) return Array.empty
        val w = img.width
        val h = img.height
        val canvas = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
        canvas.width = w
        canvas.height = h
        val ctx = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        ctx.drawImage(img, 0, 0)
        val data = ctx.getImageData(0, 0, w, h).data
        // Fix 58 (BB v2.4.24): emit RAW PIXEL COORDINATES directly — no bounding
        // box, no normalisation. The placement bitmap is pixel-1:1 with the
        // moon image, so each magenta pixel's (x, y) is the on-image position
        // where a sprite may be centred. Sample every 6th pixel (same density
        // as before) to keep the candidate pool a manageable size.
        val buf = scala.collection.mutable.ArrayBuffer.empty[(Double, Double)]
        var py = 0
        while (py < h) {
            var px = 0
            while (px < w) {
                val i = (py * w + px) * 4
                val r = data(i)
                val g = data(i + 1)
                val b = data(i + 2)
                if (r > 200 && g < 60 && b > 200) {
                    buf += ((px.toDouble, py.toDouble))
                }
                px += 6
            }
            py += 6
        }
        buf.toArray
    }

    def horizontal : Array[(Double, Double)] = {
        if (pointsHorizontal.isEmpty)
            pointsHorizontal = scala.Some(sample("bb-moon-h-place"))
        pointsHorizontal.get
    }
    def vertical : Array[(Double, Double)] = {
        if (pointsVertical.isEmpty)
            pointsVertical = scala.Some(sample("bb-moon-place"))
        pointsVertical.get
    }

    // Visible-disc geometry on bb-moon-high-res.webp (measured): centre + radius.
    private val discCx = 513.0
    private val discCy = 440.0
    private val discR  = 379.0

    /** Mean half-extent (in image px) used as a collision radius for a sprite of
      * the given box height and width/height aspect. A blend of the half-height
      * and half-width so tall-thin and short-wide sprites both behave sensibly. */
    private def spriteRadius(hPx : Double, aspect : Double) : Double =
        0.5 * hPx * (0.6 + 0.4 * aspect)

    /** Size-aware scatter. `heightsPx` gives each unit's sprite box height in
      * moon-image pixels (same order as the caller's unit list) and `aspects`
      * its width/height ratio. Returns one centre point per unit, in the SAME
      * order as the inputs.
      *
      * Two stages:
      *   1. Seed placement, LARGEST unit first, choosing each centre from the
      *      magenta candidate pool to maximise the minimum EDGE GAP to the
      *      already-placed sprites (centre distance minus both collision radii).
      *      Edge-gap (not raw centre distance) is what actually prevents overlap:
      *      two big sprites can have distant centres yet still overlap, while the
      *      disc has empty space a size-aware search will find.
      *   2. Relaxation: iteratively push any pair whose centres are closer than
      *      the sum of their radii apart, clamping every centre so the whole
      *      sprite stays inside the visible disc. This drains residual overlap
      *      into the empty space (offline: avg units >50%-covered drops from
      *      ~1.4 to ~0.07 at the same total-area budget). */
    def scatterSized(useHorizontal : Boolean, seed : Int, heightsPx : Array[Double], aspects : Array[Double]) : Array[(Double, Double)] = {
        val n = heightsPx.length
        val pool = if (useHorizontal) horizontal else vertical
        if (pool.isEmpty || n <= 0) return Array.empty
        val rng = new scala.util.Random(seed)

        // The rules text occupies the lower part of the disc. Block the ENTIRE text
        // band for ALL units (no size exception): the band runs from where the text
        // starts (y=500) down past the bottom of the visible disc (centre 440 + radius
        // 379 = 819), full width. No unit — large or small — may be placed where its
        // sprite touches this band, so nothing lands on the text or in the scraps
        // between text lines.
        val textZones : Array[(Double, Double, Double, Double)] = Array(
            (0.0, 560.0, 1024.0, 820.0)
        )
        // A candidate position (px,py) is the sprite's CENTRE; a sprite of height h
        // occupies [py - h/2, py + h/2] vertically. Reject the position if the sprite's
        // vertical span overlaps the text band (full-sprite check, not just centre).
        def spriteIntrudesTextZone(px : Double, py : Double, h : Double) : Boolean = {
            val top = py - h / 2.0
            val bot = py + h / 2.0
            var z = 0
            while (z < textZones.length) {
                val (x1, y1, x2, y2) = textZones(z)
                if (px >= x1 && px <= x2 && bot >= y1 && top <= y2) return true
                z += 1
            }
            false
        }

        val radii = Array.tabulate(n)(i => spriteRadius(heightsPx(i), aspects(i)))

        // ---- Stage 1: largest-first, edge-gap seed placement ----
        val order = (0 until n).sortBy(i => -heightsPx(i)).toArray
        val px = new Array[Double](n)
        val py = new Array[Double](n)
        val placedIdx = scala.collection.mutable.ArrayBuffer.empty[Int]
        var oi = 0
        while (oi < order.length) {
            val idx = order(oi)
            val rSelf = radii(idx)
            // No unit — of any size — may sit where its sprite touches the text band.
            val hSelf = heightsPx(idx)
            val filtered = pool.filter { case (cx, cy) => !spriteIntrudesTextZone(cx, cy, hSelf) }
            val unitPool = if (filtered.nonEmpty) filtered else pool
            var best = unitPool(rng.nextInt(unitPool.length))
            var bestScore = Double.NegativeInfinity
            var tries = 0
            while (tries < 250) {
                val cand = unitPool(rng.nextInt(unitPool.length))
                var minGap = Double.MaxValue
                var k = 0
                while (k < placedIdx.length) {
                    val j = placedIdx(k)
                    val dx = cand._1 - px(j)
                    val dy = cand._2 - py(j)
                    val gap = Math.sqrt(dx * dx + dy * dy) - rSelf - radii(j)
                    if (gap < minGap) minGap = gap
                    k += 1
                }
                if (placedIdx.isEmpty) minGap = 1e9
                if (minGap > bestScore) { bestScore = minGap; best = cand }
                tries += 1
            }
            px(idx) = best._1
            py(idx) = best._2
            placedIdx += idx
            oi += 1
        }

        // ---- Stage 2: relaxation (push overlapping pairs apart, keep in disc) ----
        def clampCentre(i : Int) : Unit = {
            val halfH = heightsPx(i) / 2.0
            val maxR = Math.max(discR - halfH * 1.15, 0.0)
            val dx = px(i) - discCx
            val dy = py(i) - discCy
            val d = Math.sqrt(dx * dx + dy * dy)
            if (d > maxR && d > 0.0) {
                val k = maxR / d
                px(i) = discCx + dx * k
                py(i) = discCy + dy * k
            }
            // Also keep the sprite OUT of the text band: relaxation can push a unit
            // down onto the text, so if its sprite bottom would enter the band, lift
            // its centre up so the whole sprite sits above the band's top edge.
            var z = 0
            while (z < textZones.length) {
                val (x1, y1, x2, y2) = textZones(z)
                if (px(i) >= x1 && px(i) <= x2 && (py(i) + halfH) >= y1 && (py(i) - halfH) <= y2) {
                    py(i) = y1 - halfH - 1.0
                }
                z += 1
            }
        }
        var it = 0
        while (it < 60) {
            val dispX = new Array[Double](n)
            val dispY = new Array[Double](n)
            var a = 0
            while (a < n) {
                var b = a + 1
                while (b < n) {
                    val dx = px(b) - px(a)
                    val dy = py(b) - py(a)
                    var dist = Math.sqrt(dx * dx + dy * dy)
                    if (dist < 0.01) dist = 0.01
                    val need = radii(a) + radii(b)
                    if (dist < need) {
                        val push = (need - dist) / 2.0
                        val ux = dx / dist
                        val uy = dy / dist
                        dispX(a) -= ux * push; dispY(a) -= uy * push
                        dispX(b) += ux * push; dispY(b) += uy * push
                    }
                    b += 1
                }
                a += 1
            }
            var i = 0
            while (i < n) {
                px(i) += dispX(i) * 0.5
                py(i) += dispY(i) * 0.5
                clampCentre(i)
                i += 1
            }
            it += 1
        }

        Array.tabulate(n)(i => (px(i), py(i)))
    }
}

// Faceless Blight (FBE) — Faction-Card dice-pool detail overlay state (Task 3.11.9 / §4.0.7).
// FBE's pseudo-currency is the list of dice on its Faction Card (§1.6/§2.4), stored as
// pip values 1-6 on game.fbeCardDice. This object mirrors the Cursed-Tomes / dynamic-overlay
// pattern (TSCursedTomesOverlay): the main render loop in CthulhuWarsSolo.scala copies the
// live dice into FBEFactionCardOverlay.dice each tick, and info("FBE","FactionCard") renders
// the detail panel. Faces follow FBEExpansion.face: pip 6 = Kill, 4-5 = Pain, 1-3 = Miss.
// Byagoona's combat = the count of Kill+Pain faces (pip >= 4). All mutations to the underlying
// list flow through Hard actions only (Task 3.11.2); this object is render-only state.
object FBEFactionCardOverlay {
    // Pip values (1-6) currently on the FBE Faction Card, copied from displayGame each tick.
    var dice : $[Int] = $
    // Whether FBE is in the current game (drives whether the strip/overlay renders at all).
    var inGame : Boolean = false
    // True once any dice source is acquired (Awaken / Changeling Adherents), so the strip can
    // show "0" rather than hide entirely, per FCG learning #9.
    var sourceAcquired : Boolean = false
}

object Overlays {
    val overlay = new InfoOverlay(dom.document.getElementById("overlay").asInstanceOf[html.Element])
    var temp = false

    // [2026-04-03] Force-refresh the overlay if it's currently showing
    def refreshIfShowing() {
        if (overlay.showing.any) {
            // Regenerate content by re-clicking with the same args
            // Clear showing so show() doesn't early-return
            val wasShowing = overlay.showing
            overlay.showing = None
            // Re-show with current data
            val text = info($("RoA"))
            if (text.any) {
                overlay.show(text.get)
            }
        }
    }

    @JSExportTopLevel("onExternalClick")
    def onExternalClick(s : Any*) {
        temp = false

        println("onExternalClick args: " + s.mkString(" | "))
        val text = info(s.$)
        println("onExternalClick text.any=" + text.any)

        overlay.soonHide = 0
        overlay.soonShow = 0

        if (text.none)
            overlay.hide()
        else {
            overlay.toShow = text
            overlay.soonShow = 3
            overlay.soonHide = 0
        }
    }

    @JSExportTopLevel("onExternalOver")
    def onExternalOver(s : Any*) {
        // println("onExternalOver " + s)

        if (overlay.showing.none || overlay.soonHide > 0) {
            overlay.toShow = info(s.$)
            if (overlay.toShow.any) {
                overlay.soonShow = 30
                overlay.soonHide = 0
                temp = true
            }
        }
    }

    @JSExportTopLevel("onExternalOut")
    def onExternalOut(s : Any*) {
        // println("onExternalOut " + s)

        if (overlay.showing.any || overlay.soonShow > 0) {
            if (temp) {
                overlay.soonHide = 20
                overlay.soonShow = 0
                temp = false
            }
        }
    }

    def imageSource(id : String) = hrf.web.getElem(id).as[dom.html.Image]./(_.src).|!("unknown image source " + id)



    // Fix HB-77 (2026-06-06): Y'Golonac dynamic awaken-cost display reads the
    // current DC spellbook count from the live Game. Set by the main render
    // loop on each draw (CthulhuWarsSolo.scala uses displayGame).
    var currentGame : |[Game] = None

    implicit class ElementString(val s : String) extends AnyVal {
        def & = "<span style=inline-block>" + s + "</span>"
    }

    // The main info() match had grown large enough to blow the JVM 64KB
    // single-method bytecode limit once the Dunwich cases were added, so the
    // Dunwich (Whateley Clan + Dire Yog-Sothoth) overlays live in their own
    // method and info() delegates to it first.
    def info(s : $[Any]) : |[String] = { val d = infoDunwich(s); if (d.any) d else { val c = infoCats(s); if (c.any) c else { val fm = infoFM(s); if (fm.any) fm else { val g = infoDGT(s); if (g.any) g else { val y = infoYuggoth(s); if (y.any) y else { val p = infoPrimeval(s); if (p.any) p else { val sh = infoShaggai(s); if (sh.any) sh else { val dl = infoDreamlands(s); if (dl.any) dl else infoMain(s) } } } } } } } }

    // Yuggoth map rules icons live in their own method (kept out of infoMain's giant
    // match — adding them inline pushed that generated method past the JVM's 64KB
    // bytecode-per-method limit: "Method too large: Overlays$.infoMain$1").
    def infoYuggoth(s : $[Any]) : |[String] = (s @@ {
        // ── Yuggoth: Laboratory icon (Laboratory + Surgery sections, combined) ──
        case $("YuggothLaboratory", _ : Boolean) => yuggothIconOverlay("The Laboratory", "yuggoth-laboratory",
            "<div class='p bt white-glow'>A player that Controls a Gate in the Laboratory Area may perform the Surgery Action.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, and Yog-Sothoth is in the Laboratory Area while another Faction Controls a normal Gate there, both Factions may perform Surgery.</div>" +
            "<div class='p black-border'><span class='ability-color'>Surgery</span> <span class='cost-color'>(Action: Cost 1)</span><span class='nt'>: If you Control the Laboratory Gate, Eliminate up to 4 of your Cultists in play and replace them with an equal number of Brain Cylinder tokens in your Faction's Color. You must place these Brain Cylinders in the same Area(s) as the Cultists they replace—they can replace your Cultists on Gates, immediately retaking Control of those Gates. You can also swap out Cultists that are not on the Map, but still in play (such as some of Cthulhu's Cultists which are Submerged, or Sleeper's Acolyte that is on a Cursed Slumbering Gate. (Those guys are just having really bad dreams).</span></div>" +
            "<div class='p bt white-glow'>If the Yellow Sign faction is in play, Eliminating a Cultist in this way does not trigger their Passion Spellbook.</div>" +
            "<div class='p bt white-glow'>If the Bubastis faction is in play, their Earth Cats may be turned into Brain Cylinders.</div>")

        // ── Yuggoth: Brain Cylinder icon (Brain Cylinders section, full text) ──
        case $("YuggothBrainCylinder", _ : Boolean) => yuggothIconOverlay("Brain Cylinders", "yuggoth-brain-cylinder",
            "<div class='p bt white-glow'>Brain Cylinders are Cultist Units that are treated as Cultists in every way but three. They may be targeted by any Spellbooks or Abilities that target or reference Cultists without specifying Acolytes.</div>" +
            "<div class='p bt white-glow'>Brain Cylinders cannot be Recruited normally or placed on the Map due to any ability other than Surgery.</div>" +
            "<div class='p bt white-glow'>Brain Cylinders cannot use the Move action on their own. To Move a Brain Cylinder, one of your other Units in the Area must Move or use a movement-like ability that allows movement of unspecified Units, and then they may bring any number of Brain Cylinders present along with them for no additional Cost. In addition, Brain Cylinders cannot be assigned Pain results or be affected by Pain-like retreats, but they also do not prevent Units which battled their Faction from being Pained into their Area.</div>" +
            "<div class='p bt white-glow'>When a Brain Cylinder is Captured, the capturing Faction may optionally choose to Convert the captured Cylinder by replacing it with one of their own available Cylinders, instead of taking possession of the Unit for sacrifice. This still counts as a Capture for purposes of Spellbooks and Abilities.</div>")

        // ── Yuggoth: Slime Mold icon (Slime Molds section, full text) ──
        case $("YuggothSlimeMold", _ : Boolean) => yuggothIconOverlay("Slime Molds", "yuggoth-slime-mold",
            "<div class='p bt white-glow'><b>Combat: 2</b></div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Call Slime Mold (Action: Cost 0 or 1)</span></div>" +
            "<div class='p bt white-glow'>If you Control the Gate on the Slime Sea Overlook, place a Slime Mold in any Slime Sea Area. If no Slimes are in play, this costs 0. If at least one Slime is in play, pay 1.</div>" +
            "<div class='p bt white-glow' style='margin-top:1em;'><b>Slime Mold Rules:</b></div>" +
            "<div class='p bt white-glow'>A player that Controls a Gate in a No Slime Mold Area may take the Slime Mold Loyalty Card. They control all Slime Molds on the map. If another Faction takes Control of this Gate, all Slime Molds in play change allegiance to the new Faction. If the Gate is Abandoned, all Slime Molds become uncontrolled. This also means that they would no longer count as part of any Faction for purposes of being Pained.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, and Yog-Sothoth is in the Slime Sea Overlook while another Faction Controls a normal Gate there, only the other Faction may take the Loyalty Card.</div>" +
            "<div class='p bt white-glow'>The Slime Molds are Neutral Monster Units which are considered to have 1 Cost. When uncontrolled, they are also considered to have no Spellbooks, Doom, Power, or any other normal features of a Faction for any purposes. They may be targeted by any Spellbooks or Abilities that target or reference Monsters without requiring a faction be named.</div>" +
            "<div class='p bt white-glow'>If the Black Goat faction is in play, Avatar may be used on Slime Molds despite the Spellbook requiring an enemy faction be named.</div>" +
            "<div class='p bt white-glow'>Slime Molds cannot be Summoned normally or placed on the Map due to any ability other than Call Slime Mold. When Called, Slime Molds are placed into a Slime Mold Area.</div>" +
            "<div class='p bt white-glow'>If the Black Goat faction is in play, Fertility Cult may be used to Call Slime Molds alongside Summoning other Monsters, but these Slime Molds must still appear in a Slime Mold Area.</div>" +
            "<div class='p bt white-glow'>Slime Molds cannot use a Move Action to go to the No Slime Mold Area, but may be Pained there or transferred there by a movement-like ability.</div>" +
            "<div class='p bt white-glow'>If the Windwalker faction is in play, Windwalker chooses where the Slimes retreat when using Howl against them.</div>", "10vh")

        // ── Yuggoth: Green Pyramid icon (Green Pyramid section, full text) ──
        case $("YuggothGreenPyramid", _ : Boolean) => yuggothIconOverlay("The Green Pyramid", "yuggoth-green-pyramid",
            "<div class='p bt white-glow'>The Green Pyramid consists of 2–4 Areas marked with Gate Glyphs. If a faction controls a Gate on an Area with the Gate Glyph, that Gate earns 3 Power instead of 2 during the Gather Power Phase.</div>")

        // ── Yuggoth: Watcher icon (Watcher section, start up to but not including the
        // Dice Glyph paragraph — the Awaken-by-die-roll mechanic is the Dice Glyph icon below) ──
        case $("YuggothWatcher", _ : Boolean) => {
            val status = currentGame./(g => if (g.watcherAsleep) "Asleep" else "Awakened").|(if (true) "Asleep" else "Awakened")
            val decay = currentGame./(_.watcherPosition).|(12)
            yuggothWatcherOverlay("The Watcher", "yuggoth-watcher",
                "<div class='p bt white-glow' style='font-weight:bold;text-align:center;'>" + status + "</div>" +
                "<div class='p bt white-glow' style='font-weight:bold;text-align:center;'>Watcher Decay Token on Doom Track: " + decay + "</div>" +
                "<div class='p bt white-glow' style='font-weight:bold;text-align:center;'>Combat: " + decay + "</div>",
                "<div class='p bt white-glow'>The Watcher is a non-player Great Old One Unit which is considered to have 0 Cost, no Special Abilities, and no Spellbooks, Doom, Power, or any other normal features of a Faction for any purposes. It may not be targeted by any Spellbooks or Abilities. It is only considered an enemy Great Old One while Awake.</div>" +
                "<div class='p bt white-glow'>At the beginning of each Doom Phase, if the Watcher is already Awake, it Decays. Roll a die and lower the Watcher Token's position on the Doom Track by that many spaces. If it Decays to 0, it is Killed and removed from the Map. Flip the Watcher token to its dark side. Do not Decay the Watcher if it Awakened in this Doom Phase.</div>" +
                "<div class='p bt white-glow' style='margin-top:1em;'>At the start of each Action Phase, if the Watcher is Awake then it will Attack before the First Player's turn.</div>" +
                "<div class='p bt white-glow'>Once per player, in player order and starting with the First Player, the controlling player must Move the Watcher into an adjacent Area of his choice containing Faction Units. If no Faction Units are in an adjacent Area, the Watcher must be moved to an Area containing Faction Units. Immediately after moving, the Watcher initiates a Battle against each Faction in that Area, attacking them separately and independently, in the order chosen by the current controller. If the Slime Molds are currently uncontrolled, the Watcher does not attack them. Each of these Battles in a single Area count as a single Watcher Attack. Afterward, control moves onto the next player, until all players have gotten a turn controlling the Watcher or the Watcher has been Killed. After this, the Action Phase proceeds as normal starting with the First Player's turn.</div>" +
                "<div class='p bt white-glow'>Any player may initiate or participate in a Battle against the Watcher. For each Kill result, reduce the position of the Watcher Token by 1 on the Doom Track. The Watcher is immune to Pain results.</div>" +
                "<div class='p bt white-glow'>If the Great Cthulhu faction is in play, it may satisfy its spellbook requirement by scoring a Kill against the Watcher.</div>" +
                "<div class='p bt white-glow'>If the Crawling Chaos faction is in play, Nyarlathotep may gain 2 Elder Signs for scoring a Kill against the Watcher, but may not gain additional Elder Signs for additional Kills scored in the same Battle.</div>" +
                "<div class='p bt white-glow'>If the Ancients faction is in play, Unholy Ground may be used to reduce the position of the Watcher Token by 1 on the Doom Track.</div>")
        }

        // ── Yuggoth: Dice Glyph icon (the text directly beneath the Dice Glyph image —
        // the Awaken-by-die-roll mechanic, distinct from the Watcher text above) ──
        case $("YuggothDiceGlyph", _ : Boolean) => yuggothIconOverlay("Dice Glyph — Awakening the Watcher", "yuggoth-dice-glyph",
            "<div class='p bt white-glow'>The Green Pyramid Areas are marked with a Dice Glyph labeled \"1\", \"2\", \"3\", and \"4\". At the end of each Doom Phase (after everyone has had a chance to perform a Ritual of Annihilation), roll a six-sided die if there is a Controlled Gate in an Area with a Dice Glyph. If the die result matches the label of a Green Pyramid Area with a Controlled Gate, the Watcher Awakens. Flip the Watcher Token to its light (Awakened) side. Alternatively, should any player's Doom Marker pass over the Watcher Token while it is set to its dark side, flip it to its light side. Either way, if the Watcher Token is set to its light side in the Doom Phase, the Watcher Awakens. Place the Watcher on the Watcher Postern. Do not Awaken the Watcher if it Decayed to 0 in this Doom Phase.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, Yog-Sothoth counts as a Controlled Gate for the purpose of Awakening the Watcher.</div>")

        case _ => ""
    }).but("")

    // Shaggai map rules icons (own method for the same 64KB reason as infoYuggoth).
    // Text is the designer map's four overlays, plus George's rulings of 2026-12-29.
    def infoShaggai(s : $[Any]) : |[String] = (s @@ {
        case $("ShaggaiHintCard", _ : Boolean) => yuggothIconOverlay("Shaggai Hint Card", "",
            "<div class='h2 black-border'><span class='lb inline-block'>Game Set Up</span></div>" +
            "<div class='p bt white-glow'>The First Player places a Worm of Ghroth in the Worm That Gnaws in the Night Area.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Action Phase</span></div>" +
            "<div class='p black-border'><span class='ability-color'>Move</span> <span class='nt'>&mdash; You may skip over Eradicated Areas when Moving. If any Units do so, Eliminate one of the Units Moving.</span></div>" +
            "<div class='p black-border'><span class='ability-color'>Cosmic Power</span> <span class='cost-color'>(Action: Cost 6)</span><span class='nt'>: If you Control a Gate in an Area with a Worm, place any Spellbook without meeting its requirement.</span></div>" +
            "<div class='p black-border'><span class='ability-color'>Ignore Area restrictions</span> <span class='cost-color'>(2 additional Power)</span><span class='nt'>: If you Control a Gate in an Area with a Worm, you may Awaken a Great Old One that is tied to a particular place (such as a Start Area) in any Area. All other requirements must still be met.</span></div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>End of the Doom Phase</span></div>" +
            "<div class='p black-border'><span class='ability-color'>1. Degrade Worms</span> <span class='nt'>&mdash; Roll one Worm Degradation die per player. Each Worm whose number matches a result becomes an Eradication Marker, and everything in its Area is removed. If no Worm matches, no Eradication Markers are placed.</span></div>" +
            "<div class='p black-border'><span class='ability-color'>Compensation</span> <span class='nt'>&mdash; 1 Elder Sign for each of your Controlled Gates and Faction Great Old Ones removed, and 1 Power for each of your Units removed. The Ancients gain 1 Doom for each Cathedral.</span></div>" +
            "<div class='p black-border'><span class='ability-color'>2. Place New Worms</span> <span class='nt'>&mdash; Starting with the First Player, each player places one Worm in an Area without one that is adjacent to the Worm That Gnaws in the Night Area or to an Eradicated Area.</span></div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>End of the Game</span></div>" +
            "<div class='p bt white-glow'>If there are ever fewer than 2 non-Eradicated Areas per player, the game immediately ends. The player with the most Doom wins, if they have all 6 Spellbooks. If no player has all 6, no one wins.</div>" +
            "<div class='p bt white-glow'>All areas with \"Ocean Belt\" in their names are considered ocean Areas, and no others.</div>", "10vh")

        case $("ShaggaiWorm", _ : Boolean) => yuggothIconOverlay("Worms of Ghroth", "shaggai-worm-icon",
            "<div class='p bt white-glow'>The First Player places a Worm of Ghroth at The Worm that Gnaws in the Night during Set Up.</div>" +
            "<div class='p bt white-glow'>If the Ancients faction is in play, they may not set up in the Worm That Gnaws in the Night Area.</div>" +
            "<div class='p bt white-glow'>Worms of Ghroth are non-player Units which have no Unit type and do nothing by themselves. They cannot be Battled, Eliminated, targeted by Spellbooks or Abilities, or interacted with in any way. There can only be one Worm in an Area.</div>" +
            "<div class='p bt white-glow'>Each Worm of Ghroth is labeled on its base \"1\", \"2\", \"3\", \"4\", \"5\", or \"6\".</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Placing New Worms (end of each Doom Phase, after Eradication)</span></div>" +
            "<div class='p bt white-glow'>Once per player, in player order and starting with the First Player, the controlling player places one Worm in an Area not containing a Worm that is either adjacent to the Worm that Gnaws in the Night Area or to an Eradicated Area. Afterward, control moves onto the next player, until all players have placed a Worm or there are no Worms or legal Areas remaining.</div>" +
            "<div class='p bt white-glow'>If the Bubastis faction is in play, Worms of Ghroth may not be placed on the Moon tile.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Controlling a Gate with a Worm</span></div>" +
            "<div class='p bt white-glow'>If you Control a Gate in an Area with a Worm, you may perform the Cosmic Power Action. In addition, by paying 2 additional Power, you may Awaken in any Area a Great Old One that is tied to a particular place: Cthulhu, Ghatanothoa, Rhan Tegoth, Ithaqua, Gla'aki, Y'Golonac or Shudde M'ell. It need not be placed in the Worm's Area. All other Awakening requirements must still be met. For example, Cthulhu can be placed in any Area, not only the one with his Glyph or the one with your Gate and the Worm.</div>" +
            "<div class='p black-border'><span class='ability-color'>Cosmic Power</span> <span class='cost-color'>(Action: Cost 6)</span><span class='nt'>: Place any Spellbook (including those of the Independent Great Old Ones) simply by spending 6 Power instead of meeting that Spellbook's requirement.</span></div>" +
            "<div class='p bt white-glow'>If the Ancients faction is in play, they may need Cosmic Power for a Cathedral Spellbook requirement they can no longer meet.</div>" +
            "<div class='p bt white-glow'>If the Bubastis faction is in play, they may perform Cosmic Power without Controlling a Gate in an Area with a Worm. However, they may not bypass Area-based restrictions because the Moon cannot have a Worm.</div>", "10vh")

        case $("ShaggaiDegradationDie", _ : Boolean) => yuggothIconOverlay("Worm Degradation Die — Eradication", "shaggai-degradation-die-icon",
            "<div class='p bt white-glow'>At the end of each Doom Phase (after everyone has had a chance to perform a Ritual of Annihilation), check for Eradication. Roll one Worm Degradation die for each player and replace any Worms whose label matches the die result with an Eradication Marker, then remove any Gate, Cathedral, or other game marker (such as the Ice Age Marker) and Eliminate any Units in the Eradicated Area. If no Worm matches a result, no Eradication Markers are placed.</div>" +
            "<div class='p bt white-glow'>Players receive 1 Elder Sign for each of their Controlled Gates or Faction Great Old Ones so removed and 1 Power for each of their Units so removed.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, Yog-Sothoth receives 1 Power and 2 Elder Signs in compensation as both a Faction Great Old One and as a Controlled Gate.</div>" +
            "<div class='p bt white-glow'>If the Ancients faction is in play, Cathedrals receive 1 Doom in compensation.</div>" +
            "<div class='p bt white-glow'>The Invasion: an Invasion-Controlled Lord's Shadow removed gives 2 Elder Signs instead of any other reward, and an Eradicated Area with Portents gives 1 Elder Sign. If another faction Controls the Shadow through its Gate, that faction gets 1 Elder Sign for the Shadow as well as for the Gate.</div>", "20vh")

        case $("ShaggaiEradicationMarker", _ : Boolean) => yuggothIconOverlay("Eradication Markers", "shaggai-eradication-icon",
            "<div class='p bt white-glow'>Units and game markers may not be Moved, Retreated, or otherwise placed into an Eradicated Area. If you have Units adjacent to an Eradicated Area, they may be Moved \"skipping over\" that Area so that it does not count against the range of the Move, but one of the Units Moving during this Move Action must be Eliminated. Any number of Units may be moved across any number of Eradicated Areas from multiple Areas, but only one Unit must be Eliminated per Move Action. This Elimination does not apply to Movement-like abilities such as Submerge or Avatar which allow a Unit to relocate without actually passing through an Area, even from an Area surrounded by Eradication Markers. Abilities that Move Units without teleporting them, such as Screaming Dead, do cost a Unit.</div>" +
            "<div class='p bt white-glow'>Flight also costs a Unit when it passes an Eradicated Area. That Area does not count against its range.</div>" +
            "<div class='p bt white-glow'>Scavenge, Animated Rush, It Walks Unseen, Pilgrimage and Manned Battlements may skip at the same cost.</div>" +
            "<div class='p bt white-glow'>Units may not be Retreated into or through Eradicated Areas. If they cannot Retreat, one Unit is Eliminated as per the normal Battle rule. Abilities that involuntarily Move enemy Units may not Move or Retreat them into Eradicated Areas.</div>" +
            "<div class='p bt white-glow'>Powers that force another Faction's Units to Move as a group (Byatis, Father Dagon, Mother Hydra) reach across an Eradicated Area and Eliminate nobody. Other abilities whose text says adjacent, such as Idolatry, do not reach across.</div>" +
            "<div class='p bt white-glow'>If the Yellow Sign faction is in play, Eliminating a Cultist by skipping over an Eradicated Area triggers their Passion Spellbook.</div>" +
            "<div class='p bt white-glow'>If there are ever fewer than 2 non-Eradicated Areas per player, then the game immediately ends (for example, fewer than 6 with 3 players). The player with the most Doom wins, as long as they have all 6 Spellbooks. If no player has all 6, no one wins.</div>", "20vh")
        case _ => ""
    }).but("")

    // Primeval map rules icons (own method for the same 64KB reason as infoYuggoth).
    // Text is the designer map's two overlays.
    def infoPrimeval(s : $[Any]) : |[String] = (s @@ {
        case $("PrimevalGlacier", _ : Boolean) => yuggothIconOverlay("Glaciers", "prim-glacier-icon",
            "<div class='h2 black-border'><span class='lb inline-block'>First Doom Phase</span></div>" +
            "<div class='p bt white-glow'>At the end of the first Doom Phase (after everyone has had a chance to perform a Ritual of Annihilation), place a Glacier in each player's Start Area (whether or not it contains a Glacier Glyph). If you have any Units Controlling Gates, remove them from these Gates (they stay in their respective Areas) and replace them by placing a Glacier onto each of these Gates.</div>" +
            "<div class='p bt white-glow'>If the Windwalker faction is in play, a Glacier appears only on the Area in which they started, not in their other, vacant Start Area.</div>" +
            "<div class='p bt white-glow'>If the Bubastis faction is in play, a Glacier appears on the Moon, but has no effect as Control of the Moon may not be seized from Bubastis.</div>" +
            "<div class='p bt white-glow'>If the Daemon Sultan faction is in play, a Glacier appears on their Start Area regardless of whether a Gate is present.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Under the Ice</span></div>" +
            "<div class='p bt white-glow'>Once placed, Glaciers are permanent. They can never be moved or removed from the Map.</div>" +
            "<div class='p bt white-glow'>During the Gather Power Phase, Gates in Areas occupied by Glaciers are considered Abandoned. For example, if there are 4 Gates occupied by Glaciers, these would provide each Faction with 4 Power. This means that the Primeval Map is Power-rich.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, Yog-Sothoth may never be covered by a Glacier, even if his Area has a Glacier Glyph and is selected.</div>" +
            "<div class='p bt white-glow'>If someone ever Creates a Gate in an Area that already contains a Glacier, that Glacier is immediately placed atop the new Gate—the Unit that Created the Gate will never have a chance to Control it.</div>" +
            "<div class='p bt white-glow'>If The Invasion faction is in play, Glaciers cover Lord's Shadows in the same way as Gates. Nobody Controls a covered Lord's Shadow, and it is considered Abandoned.</div>" +
            "<div class='p black-border'><span class='ability-color'>Optional</span> <span class='nt'>&mdash; The Primeval Map can be played without the Glacier mechanic.</span></div>", "10vh")

        case $("PrimevalGlacierGlyph", _ : Boolean) => yuggothIconOverlay("Glacier Glyph — Advancing Glaciers", "prim-glacier-glyph-icon",
            "<div class='p bt white-glow'>On all subsequent Doom Phases, at the end of the Doom Phase (after everyone has had the opportunity to perform a Ritual of Annihilation), the First Player must select 2 Areas on the Map that have the Glacier Glyph; these Areas cannot already have Glaciers in them. Place a Glacier in each of these 2 Areas. If there is a Gate in a selected Area the Glacier goes on top of that Gate, displacing any Controlling Unit (who remains in the Area). If there is a Chaos Gate in a selected Area, exchange the Chaos Gate with a normal Gate, place the Glacier on top of the Gate, and displace any Controlling Unit. Once every Area with a Glacier Glyph possesses a Glacier, no more Glaciers need to be placed; the remaining Areas are safe.</div>" +
            "<div class='p bt white-glow'>If the Ancients faction is in play, they may not set up in an Area with a Glacier Glyph.</div>" +
            "<div class='p bt white-glow'>All areas with \"Ocean\" in their names are considered ocean Areas, and no others.</div>", "20vh")

        case _ => ""
    }).but("")

    // Dreamlands map rules icons (own method for the same 64KB reason as infoYuggoth).
    // Text is the designer map's four overlays with the corrections of the map audit.
    def infoDreamlands(s : $[Any]) : |[String] = (s @@ {
        case $("DreamlandsTunnels", _ : Boolean) => yuggothIconOverlay("Tunnels", "dreamlands-tunnels-icon",
            "<div class='p bt white-glow'>The Surface and Underworld Maps are not connected geographically, and do not have wraparound. Both maps are flat: Units cannot move from one edge to another.</div>" +
            "<div class='p bt white-glow'>There are four Tunnel Glyphs on each map, marked \"A\", \"B\", \"C\", and \"D\". An Area with one of these Glyphs is considered adjacent for all purposes to the Area on the other board with an identical Glyph. Tunnels are the primary means of traveling from one map to the other, but Movement-type abilities like Avatar, Seek and Destroy, Submerge, and Horror Steed allow free movement between both boards.</div>" +
            "<div class='p bt white-glow'>A Pained Unit in a Tunnel Area can Retreat through the Tunnel, for example from Zura to the Ruins of Karoth.</div>" +
            "<div class='p bt white-glow'>If the Ancients faction is in play, they may set up in an Area with a Tunnel Glyph.</div>" +
            "<div class='p bt white-glow'>All Areas with \"Sea\" in their names, or in parentheses after their names, are considered ocean Areas, and no others.</div>", "20vh")

        case $("DreamlandsCitadel", _ : Boolean) => yuggothIconOverlay("Citadels", "dreamlands-citadel-icon",
            "<div class='p bt white-glow'>Each map contains four Citadel Glyphs labeled \"1–2\", \"3\", \"4\", and \"5–6\". As an alternate victory condition, if a single player Controls Gates on all four Citadel Areas of a single map, they immediately win, regardless of Spellbooks or Doom. This victory condition is not triggered if the player only controls four Citadel Areas across both boards, or if they only control four Gates across three Citadel Areas by using abilities like The Key and the Gate.</div>" +
            "<div class='p bt white-glow'>Otherwise the game ends as normal, at 30 Doom or Instant Death.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, Yog-Sothoth in a Citadel Area counts as Controlling a Gate there, even if another Faction Controls the normal Gate in that Area. Opener of the Way can therefore win with Yog-Sothoth in one Citadel Area and 3 normal Gates in the other 3.</div>" +
            "<div class='p bt white-glow'>If the Ancients faction is in play, they may not set up in an Area with a Citadel Glyph.</div>" +
            "<div class='p bt white-glow'>The Invasion: a Lord's Shadow you Control counts as a Controlled Gate in its Area.</div>", "20vh")

        case $("DreamlandsBhole", _ : Boolean) => yuggothIconOverlay("The Bhole", "dreamlands-bhole-icon",
            "<div class='p bt white-glow'><b>Terror — Cost 0 — Combat 6</b></div>" +
            "<div class='p bt white-glow'>At the start of the game, place the Bhole in the Vale of Pnath on the Underworld map.</div>" +
            "<div class='p bt white-glow'>The Bhole is a non-player Terror Unit which is considered to have 0 Cost and no Spellbooks, Doom, Power, or any other normal features of a Faction for any purposes. It may not be targeted by any Spellbooks or Abilities.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Activation (end of each Doom Phase)</span></div>" +
            "<div class='p bt white-glow'>At the end of each Doom Phase (after everyone has had a chance to perform a Ritual of Annihilation), check for the Bhole's Activation and Attack.</div>" +
            "<div class='p bt white-glow'>If it is in an Area containing a Gate, it destroys the Gate and Eliminates any Controlling Unit. This Elimination counts as an enemy Eliminating your Unit (activating abilities like Passion). If it is in an Area without a Gate, roll a six-sided die and Move the Bhole to the Underworld Citadel whose label matches the die result, even if there is no Gate there, then destroy any Gates present and Eliminate their Controlling Units. The Bhole does not affect anything else in its Area.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, the Bhole Eliminates Yog-Sothoth if it attacks his Area, as well as destroying any normal Gate there.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Battling the Bhole</span></div>" +
            "<div class='p bt white-glow'>Any player may start a Battle against the Bhole. A single Kill Kills it. A Pain always sends it to the Vale of Pnath, ignoring normal Pain rules; if the Bhole is already there, ignore the Pain. It cannot be Eliminated by being surrounded, and Madness cannot send it elsewhere. Units who Battled the Bhole cannot be Pained to its Area, or to the Vale of Pnath if the Bhole is Pained. If the Bhole is Killed, a new Bhole reappears in the Vale of Pnath at the end of the Doom Phase, destroying any Gates present there and Eliminating their Controlling Units. A new Bhole does not roll to Move in the Doom Phase it reappears.</div>" +
            "<div class='p bt white-glow'>Spellbooks and abilities used in the Battle can only affect your own Units. For example, Howl and Demand Sacrifice do not work on the Bhole.</div>" +
            "<div class='p bt white-glow'>The Invasion: if the Bhole destroys an Invasion-Controlled Lord's Shadow, the Invasion gains 2 Elder Signs instead of any other reward or effect.</div>", "10vh")

        case $("DreamlandsZoogs", _ : Boolean) => yuggothIconOverlay("Zoogs", "dreamlands-zoogs-icon",
            "<div class='p bt white-glow'><b>Monster — Cost 0 — Combat 0</b></div>" +
            "<div class='p bt white-glow'>The 6 Zoogs start out of play, next to the Surface map, and only appear on Surface Citadels.</div>" +
            "<div class='p bt white-glow'>The Zoogs are non-player Monster Units which are considered to have 0 Cost and no Spellbooks, Doom, Power, or any other normal features of a Faction for any purposes. They may be targeted by any Spellbooks or Abilities that target or reference Monsters without requiring a faction be named.</div>" +
            "<div class='p bt white-glow'>If the Black Goat faction is in play, Avatar may be used on Zoogs despite the Spellbook requiring an enemy faction be named.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Activation (end of each Doom Phase, after the Bhole)</span></div>" +
            "<div class='p bt white-glow'>At the end of each Doom Phase, after rolling for the Bhole, check for the Zoogs' Activation and Attack. Roll 1 die for every Zoog that is not in play (6 dice in the first Doom Phase), then place each of these Zoogs on the Citadel matching their die result. When a Zoog appears on a Citadel containing a Controlled Gate, the Gate's Controller must immediately Abandon that Gate. Zoogs already on the Map stay where they are and are not rolled for. Units may not Control Gates in Areas with Zoogs.</div>" +
            "<div class='p bt white-glow'>If the Opener of the Way faction is in play, Yog-Sothoth's Control of itself is not affected by the presence of Zoogs. It still counts as a Controlled Gate in a Citadel Area with Zoogs.</div>" +
            "<div class='h2 black-border'><span class='lb inline-block'>Battling Zoogs</span></div>" +
            "<div class='p bt white-glow'>Any player may initiate a Battle against Zoogs. Each Kill result will Kill a Zoog. Each Pain result will Eliminate a Zoog, which does not count as a Kill, and will also Pain one of the attacking Faction's Units. Kill results are applied before Pain results, as normal. Units who Battled Zoogs cannot be Pained to Areas containing Zoogs. If a Zoog is Moved to a non-Citadel Area, such as by Howl or Avatar, it is Eliminated. Howl does this without reflecting a Pain.</div>" +
            "<div class='p bt white-glow'>All Killed and Eliminated Zoogs return in the next Doom Phase.</div>" +
            "<div class='p bt white-glow'>If the Black Goat faction is in play, using Necrophagy against a Zoog will result in the reflected Pains being applied to Black Goat itself, rather than the participants of the Battle.</div>", "10vh")

        case _ => ""
    }).but("")

    def infoDunwich(s : $[Any]) : |[String] = (s @@ {
        // ── DUNWICH HORROR — Whateley Clan + Dire Yog-Sothoth ──
        case $("Lavinia Whateley") => loyaltyCardWhateley("Lavinia Whateley", "lavinia-whateley-dunwich", 2, 0, "Bride of the Old Ones", "Ongoing", "If Lavinia shares an Area with any Great Old One (any Faction) at the start of an Action, she is immune to Kills, Pains, and Eliminations until after the Action ends.", "Mother of Monsters", "Doom Phase", "If you control Lavinia, pay half as much Power and/or Doom for any Independent Great Old One; Neutral Monster, Terror, or Cultist; or Clan member you acquire. Round fractions up.")
        case $("Wilbur Whateley") => loyaltyCardWhateley("Wilbur Whateley", "wilbur-whateley", 3, 0, "Yr and Nhnngr", "Doom Phase", "When you perform a Ritual of Annihilation, place a Gate (from the Pool) on Wilbur's Loyalty Card. These Gates remain even when Wilbur switches loyalty.", "Open the Way", "Action: Cost 0", "Take a Gate from Wilbur's Loyalty Card and place it anywhere on the Map (following normal Gate placement — never a second Gate in an Area that already has one).", wilburGateMarker)
        case $("Wizard Whateley") => loyaltyCardWhateley("Wizard Whateley", "wizard-whateley", 2, 0, "Clan Patriarch", "Recruit Cultist Action", "When you recruit a Cultist in Wizard Whateley's Area, it costs one fewer Power. A 0-cost Cultist gains you 1 Power.", "Magician", "Pre-Battle", "If Wizard is involved in the Battle, you may immediately muster an Independent Great Old One; Neutral Monster, Terror, or Cultist; or Clan member as if it were the Doom Phase, if all other requirements are met. Pay normal costs (unless you also Control Lavinia).")
        case $("Junior Whateley") => loyaltyCardWhateley("Junior Whateley", "junior-whateley", 4, 4, "Growth", "Doom Phase", "If Junior Whateley is in play, place any token on his Loyalty Card. These tokens remain even when Junior switches loyalty.", "Transmogrification", "Action: Cost 0", "If Junior has at least 1 token, roll a die. If the roll is equal to or less than the number of tokens, replace Junior with any Great Old One (Neutral or Faction), ignoring all Awakening requirements including cost; place Junior back in your Pool. Win or lose, discard one token. A rival's Great Old One recruited this way stays under their Control.", juniorTokenMarker, juniorTransmogUnavailable)
        case $("Dire Yog-Sothoth") => loyaltyCardIGOO("Dire Yog-Sothoth", "6 (Opener of the Way) or 10 minus your Unit's cost", "Equal to the number of enemy-Controlled Faction Great Old Ones in play", false, "Opener of the Way: You must have a Spawn of Yog-Sothoth on the Map. Pay 6 Power and replace the Spawn with Dire Yog-Sothoth. This counts as Awakening Yog-Sothoth if you have not yet done so; then each other player gains 1 Elder Sign.<br>All other Factions: You have a Great Old One in play plus your most expensive Monster or Terror. Pay 10 Power minus your Unit's cost, and replace it with Dire Yog-Sothoth.", "To Rule Them All", "Action: Cost 4", "Dire Yog-Sothoth can Capture other Great Old Ones following the same rules as Capture Cultist.", "Your Great Old One is in the same Area as two enemy Great Old Ones.", "It Walks Unseen", "Move", "When you Move any other Unit(s), you may also Move Dire Yog-Sothoth at no additional cost.")
        // Shared common text — back of all four Whateley cards. Each Whateley card
        // links here via onExternalClick('How to Recruit Whateley Clan').
        case $("How to Recruit Whateley Clan") => whateleyClanCommonText
        case $("WhateleyTheftLimiting") => spellbook("Whateley Clan Theft Limiting", "Variant", "Limit Whateley Clan members to one loyalty card claim (either purchase or theft) per Doom Phase.")

        case _ => ""
    }).but("")

    def infoFM(s : $[Any]) : |[String] = (s @@ {
        // ── FLESHMASON (FM) — HOMEBREW DESIGNER FACTION ──
        // All numbers on this card come from FMValues (solo/faction-values/fm.json).
        case $("FM") => faction(FM, "info:fm-background", FrenzyingAdze, "Battle", "If you are the Attacker in an Area with the Screaming Wall, increase your Combat by the number of Screaming Walls in play.",
            $(), $(
            (Acolyte,        FMValues.Acolyte_count, "1", "0", ""),
            (BoneSculptor,   FMValues.BoneSculptor_count,   "" + FMValues.BoneSculptor_cost,   "" + FMValues.BoneSculptor_combat,   s"""<div class=p>Spellbook: ${reference(FM, TerrifyingShriek)}</div>"""),
            (MuscleStitcher, FMValues.MuscleStitcher_count, "" + FMValues.MuscleStitcher_cost, "" + FMValues.MuscleStitcher_combat, s"""<div class=p>Spellbook: ${reference(FM, TendonFlaying)}</div>"""),
            (BodyArchitect,  FMValues.BodyArchitect_count,  "" + FMValues.BodyArchitect_cost,  "" + FMValues.BodyArchitect_combat,  s"""<div class=p>Spellbook: ${reference(FM, BlueprintsInBlood)}</div>"""),
            (ScreamingWall,  FMValues.ScreamingWall_count,  "" + FMValues.ScreamingWall_cost,  "—", s"""
                <div class=p>You may use the Create Gate Action to Create Screaming Walls instead of Gates (${FMValues.ScreamingWall_createCost} Power). You may also perform a joint Create Gate with Screaming Wall Action (${FMValues.GateWithWall_cost} Power) in an Area that lacks both a Gate and a Screaming Wall.</div>
                <div class=p>Spellbooks: ${reference(FM, TerrifyingShriek)}, ${reference(FM, CrumblingYawp)}, ${reference(FM, MannedBattlements)}, ${reference(FM, HymnOfSuffering)}</div>
                <div class=p><strong>Spiteful Chisel</strong> ${cost("(Post-Battle):")} If there are no Screaming Walls in your Pool and an enemy Great Old One was assigned a Result, return one of your Captured Acolytes from their Faction Card to the Battle Area.</div>""")
        ))

        case $("FM", CrumblingYawpReq.text) => requirement(s"Roll ${FMValues.CrumblingYawpReq_dice} or more dice in a single Combat.")
        case $("FM", HymnOfSufferingReq.text) => requirement(s"Your Units in play have ${FMValues.HymnOfSufferingReq_combat} or more Combat.")
        case $("FM", TerrifyingShriekReq.text) => requirement(s"The Screaming Wall is in Areas with ${FMValues.TerrifyingShriekReq_glyphs} of the 3 Glyph types (the Yellow Sign Glyphs).")
        case $("FM", TendonFlayingReq.text) => requirement(s"As an Action, Pay ${FMValues.TendonFlayingReq_power} Power, minus one for each Screaming Wall or Body Architect in play.")
        case $("FM", BlueprintsInBloodReq.text) => requirement(s"Have ${FMValues.BlueprintsInBloodReq_walls} Screaming Walls in Play.")
        case $("FM", MannedBattlementsReq.text) => requirement(s"Have ${FMValues.MannedBattlementsReq_walls} Screaming Walls in Play.")

        case $("FM", CrumblingYawp.name) => spellbook(CrumblingYawp.name, "Doom Phase", s"Whenever you perform the Ritual of Annihilation, choose one:<br/>1) Gain ${FMValues.CrumblingYawp_powerPerArea} Power for each Area with an enemy controlled gate and the Screaming Wall.<br/>2) Destroy all Screaming Walls at your Controlled Gates, then gain half that many Elder Signs, rounded up.")
        case $("FM", HymnOfSuffering.name) => spellbook(HymnOfSuffering.name, "Gather Power Phase", s"Gain ${FMValues.HymnOfSuffering_powerPerArea} Power for each Start Area with your Acolytes and the Screaming Wall.")
        case $("FM", TerrifyingShriek.name) => spellbook(TerrifyingShriek.name, "Post-Battle", s"The Screaming Wall adds ${FMValues.TerrifyingShriek_pains} Pain to your combat results. If a Bone Sculptor is in the Battle, apply that pain Pre-Battle instead.")
        case $("FM", TendonFlaying.name) => spellbook(TendonFlaying.name, "Post-Battle", s"For Each Muscle Stitcher that Received a Pain, choose a different option:<br/>1) Gain ${FMValues.TendonFlaying_option1Power} Power<br/>2) Gain ${FMValues.TendonFlaying_option2Power} Power<br/>3) Gain ${FMValues.TendonFlaying_option3Doom} Doom")
        case $("FM", BlueprintsInBlood.name) => spellbook(BlueprintsInBlood.name, "Ongoing", "Body Architects count as Screaming Walls for all purposes in Areas without Screaming Walls.")
        case $("FM", MannedBattlements.name) => spellbook(MannedBattlements.name, s"Action: Cost ${FMValues.MannedBattlements_cost}", "Choose an Area containing a Screaming Wall. Move any number of Units from that Area to any adjacent Areas containing the Screaming Wall.")

        case _ => ""
    }).but("")

    def infoCats(s : $[Any]) : |[String] = (s @@ {
        // ── SOMETHING ABOUT CATS — NEUTRAL MONSTERS ──
        case $("Asteroid Cat") => loyaltyCard("Asteroid Cat", 2, 1, 1, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Asteroid Cat at your controlled Gate.", "Abandoned to Lusts", "Action: Cost 0", "If an Asteroid Cat shares an Area with a Unit from another Faction that has 5 or fewer Faction Spellbooks, remove the Cat from the Map and place it on one of that enemy's empty Spellbook slots. When that enemy earns that Spellbook, return the Asteroid Cat to your Controlled Gate, and you get to choose immediately which of his available Spellbooks he must take in that slot.")
        case $("Cat from Mercury") => loyaltyCard("Cat from Mercury", 2, 1, 1, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Cat from Mercury at your controlled Gate.", "Needs Affection", "Pre-Battle", "If a Cat from Mercury is in a Battle, you can choose one or more of your Monsters present at that Battle, and immediately replace them with your Acolyte Cultists from your Pool.")
        case $("Cat from Venus") => loyaltyCard("Cat from Venus", 2, 1, 1, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Cat from Venus at your controlled Gate.", "Honeymoon", "Ongoing", "When a Cat from Venus Captures a Cultist, gain 1 Power and immediately return the Cultist to the owner's Pool.")

        // ── SOMETHING ABOUT CATS — TERROR ──
        case $("Cat from Neptune") => loyaltyCard("Cat from Neptune", 1, 1, 1, "Pay 2 Doom + 2 Power. Place at your Controlled Gate.", "The Final Ritual", "Post-Battle", "If the Cat from Neptune is Killed in a Battle, you may immediately perform a Ritual of Annihilation. If this causes the marker to move to Instant Death, the game ends after this action.")

        // ── SOMETHING ABOUT CATS — HAGARG RYONIS (Independent Elder God) ──
        case $("Hagarg Ryonis") => loyaltyCardIGOO("Hagarg Ryonis", "4", "Hagarg Ryonis rolls no dice. Instead, she adds 3 Pains to your Combat total.", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Hagarg Ryonis in the Area containing the Gate.", "Subversion", "First Player Phase", "Choose a player. If that player performs a Ritual of Annihilation in the Doom Phase, you steal 1 of the Elder Signs he earns (if any).", "You have 0 Power.", "Laziness", "Action: Cost 0", "Any faction with exactly 1 Power left loses that Power. Alternatively, pay 1 Power to force Windwalker to also lose 1 Power. You can only use this Action if Windwalker is Hibernating, or one or more enemy factions have exactly 1 Power.")
        // Faction-card silhouette click sends (name, spellbook : Boolean, facedown : Boolean) — these
        // two overloads were missing, so the overlay never matched and stayed hidden (same pattern
        // as the other IGOOs' "Faction card variants with spellbook state" cases in infoMain).
        case $("Hagarg Ryonis", spellbook : Boolean) => loyaltyCardIGOO("Hagarg Ryonis", "4", "Hagarg Ryonis rolls no dice. Instead, she adds 3 Pains to your Combat total.", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Hagarg Ryonis in the Area containing the Gate.", "Subversion", "First Player Phase", "Choose a player. If that player performs a Ritual of Annihilation in the Doom Phase, you steal 1 of the Elder Signs he earns (if any).", "You have 0 Power.", "Laziness", "Action: Cost 0", "Any faction with exactly 1 Power left loses that Power. Alternatively, pay 1 Power to force Windwalker to also lose 1 Power. You can only use this Action if Windwalker is Hibernating, or one or more enemy factions have exactly 1 Power.")
        case $("Hagarg Ryonis", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Hagarg Ryonis", "4", "Hagarg Ryonis rolls no dice. Instead, she adds 3 Pains to your Combat total.", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Hagarg Ryonis in the Area containing the Gate.", "Subversion", "First Player Phase", "Choose a player. If that player performs a Ritual of Annihilation in the Doom Phase, you steal 1 of the Elder Signs he earns (if any).", "You have 0 Power.", "Laziness", "Action: Cost 0", "Any faction with exactly 1 Power left loses that Power. Alternatively, pay 1 Power to force Windwalker to also lose 1 Power. You can only use this Action if Windwalker is Hibernating, or one or more enemy factions have exactly 1 Power.", facedown)

        case _ => ""
    }).but("")

    def infoDGT(s : $[Any]) : |[String] = (s @@ {
        // ── TRIBULATION (DGT) — HOMEBREW FACTION ──
        case $("DGT") => faction(DGT, "info:dgt-background", Dominion, "Ongoing", "When performing the Move Action, Areas with Units you control are adjacent to each other.",
            $(WhiteRider, RedRider, BlackRider, PaleRider, MartyrsCry, CosmicChaos), $(
            (Acolyte,    DGTValues.Acolyte_count, "1", "0", s"""<div class=p>Spellbook: ${reference(DGT, MartyrsCry)}</div>"""),
            (Conquest,   DGTValues.Conquest_count, "" + DGTValues.Conquest_cost, "" + DGTValues.Conquest_combat, s"""<div class=p>Spellbook: ${reference(DGT, CosmicChaos)}</div>"""),
            (Pestilence, DGTValues.Pestilence_count, "" + DGTValues.Pestilence_cost, "" + DGTValues.Pestilence_combat, s"""<div class=p>Spellbooks: ${reference(DGT, WhiteRider)}, ${reference(DGT, GodsPlague)}</div>"""),
            (War,        DGTValues.War_count, "" + DGTValues.War_cost, "" + DGTValues.War_combat + "/" + DGTValues.War_combatRedRider + "/" + DGTValues.War_combatGodsSword, s"""
                <div class=p><span class=cost-color>Cost:</span> ${DGTValues.War_cost} Power</div>
                <div class=p><span class=combat-color>Combat</span> ${DGTValues.War_combat} base, ${DGTValues.War_combatRedRider} with ${reference(DGT, RedRider)}, ${DGTValues.War_combatGodsSword} with ${reference(DGT, GodsSword)}</div>
                <div class=p>Spellbooks: ${reference(DGT, RedRider)}, ${reference(DGT, GodsSword)}</div>"""
            ),
            (Famine,     DGTValues.Famine_count, "" + DGTValues.Famine_cost, "" + DGTValues.Famine_combat, s"""<div class=p>Spellbooks: ${reference(DGT, BlackRider)}, ${reference(DGT, GodsScale)}</div>"""),
            (Death,      DGTValues.Death_count, "" + DGTValues.Death_cost, "" + DGTValues.Death_combat, s"""<div class=p>Death counts as a Great Old One to Awaken Independent Great Old Ones.</div><div class=p>Spellbooks: ${reference(DGT, PaleRider)}, ${reference(DGT, GodsHand)}</div>"""),
        ))

        case $("DGT", "Setup") => requirement(s"After Anubi, 8 Power, ${DGTValues.Acolyte_count} Acolytes and a Controlled Gate in an empty Area not adjacent to another faction's Start Area.")

        case $("DGT", WhiteRiderReq.text) => requirement("Control a Gate in an Area marked with the Dragon Glyph. Unlocks Pestilence.")
        case $("DGT", RedRiderReq.text) => requirement("Control a Gate in an Area marked with the Thorn Glyph. Unlocks War.")
        case $("DGT", BlackRiderReq.text) => requirement("Control a Gate in an Area marked with the Chevron Glyph. Unlocks Famine.")
        case $("DGT", PaleRiderReq.text) => requirement("Any player performs a Ritual of Annihilation. Unlocks Death.")
        case $("DGT", MartyrsCryReq.text) => requirement("As an Action, distribute a total amount of Power equal to the number of players to any enemy Factions of your choice.")
        case $("DGT", CosmicChaosReq.text) => requirement("As an Action, distribute a total amount of Doom equal to the number of players to any enemy Factions of your choice.")

        case $("DGT", WhiteRider.name) => spellbook(WhiteRider.name, "Ongoing", "Enemy Units in Pestilence's Area cannot Move out and cannot Retreat from that Area.")
        case $("DGT", "Mayhem") => spellbook("Mayhem", "Once Only", s"During Post-Battle, if Pestilence is present and ${DGTValues.Mayhem_pains} or more Pains are assigned to enemy Units, Gain ${DGTValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook.")
        case $("DGT", GodsPlague.name) => spellbook(GodsPlague.name, s"Action: Cost ${DGTValues.GodsPlague_cost}", "All enemy Factions with one or more Units in Pestilence's Area choose one of their Units to be Pained away. You choose the Area into which each Unit is Pained.")

        case $("DGT", RedRider.name) => spellbook(RedRider.name, "Ongoing", s"War now has ${DGTValues.War_combatRedRider} Combat.")
        case $("DGT", "Ruin") => spellbook("Ruin", "Once Only", s"During Battle, if War is present and you roll ${DGTValues.Ruin_dice} or more Combat dice, Gain ${DGTValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook.")
        case $("DGT", GodsSword.name) => spellbook(GodsSword.name, "Ongoing", s"War now has ${DGTValues.War_combatGodsSword} Combat.")

        case $("DGT", BlackRider.name) => spellbook(BlackRider.name, "Ongoing", "In Famine's Area, ignore the presence of enemy Monsters and Terrors when you Capture an enemy Cultist.")
        case $("DGT", "Rampage") => spellbook("Rampage", "Once Only", s"During Gather Power Phase, if you Sacrifice one enemy Cultist, Gain ${DGTValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook.")
        case $("DGT", GodsScale.name) => spellbook(GodsScale.name, "Ongoing", s"Enemy Spellbooks are ignored in Famine's Area. After any Faction Action, each enemy Faction may choose (in response) to have you Gain ${DGTValues.GodsScale_elderSigns} Elder Sign to flip this Spellbook face-down. At the end of the Doom Phase, flip it face-up.")

        case $("DGT", PaleRider.name) => spellbook(PaleRider.name, "Post-Battle", s"If Death is present, add ${DGTValues.PaleRider_kills} Kill to your results.")
        case $("DGT", "Despair") => spellbook("Despair", "Once Only", s"During Post-Battle, if Death is present and a Kill is assigned to a ${DGTValues.Despair_minCost}-cost or higher enemy Unit, Gain ${DGTValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook.")
        case $("DGT", GodsHand.name) => spellbook(GodsHand.name, "Ongoing", "Your Units ignore Kills and Eliminations in Death's Area.")

        case $("DGT", MartyrsCry.name) => spellbook(MartyrsCry.name, "Gather Power Phase", s"Gain ${DGTValues.MartyrsCry_powerPerAcolyte} Power for each Tribulation Acolyte in your pool and on enemy Faction Cards.")
        case $("DGT", CosmicChaos.name) => spellbook(CosmicChaos.name, "Ongoing", "Move any number of Conquests for free when you perform a Move Action during which you spend 1 or more Power.")
        case $("DGT", Dominion.name) => spellbook(Dominion.name, "Ongoing", "When performing the Move Action, Areas with Units you control are adjacent to each other.")

        case _ => ""
    }).but("")

    def infoMain(s : $[Any]) : |[String] = (s @@ {
        case $("GC") => faction(GC, "info:gc-background", Immortal, "Ongoing", "Once Cthulhu has Awakened, he costs only 4 Power each subsequent time he is Awakened. Whenever you Awaken any Great Old One, gain <span class=es>1 Elder Sign.</span>",
            $(), $(
            (Acolyte,   6, "1", "0", s"""<div class=p>Spellbook: ${reference(GC, Dreams)}</div>"""),
            (DeepOne,   4, "1", "1", s"""<div class=p>Spellbook: ${reference(GC, Devolve)}</div>"""),
            (Shoggoth,  2, "2", "2", s"""<div class=p>Spellbook: ${reference(GC, Absorb)}</div>"""),
            (Starspawn, 2, "3", "3", s"""<div class=p>Spellbook: ${reference(GC, Regenerate)}</div>"""),
            (Cthulhu,   1, "10/4", "6", s"""
                <div class=p>${cost(s"How to Awaken ${Cthulhu.name}:")}</div>
                <div class=p>${cost("1)")} There must be a Gate in Great Cthulhu's starting Area (Can be abandoned or enemy-Controlled).</div>
                <div class=p>${cost("2)")} If this is the first Awakening, pay <span class=cost-color>10 Power</span>. Otherwise pay <span class=cost-color>4 Power</span>.</div>
                <div class=p>${cost("3)")} ${Cthulhu.name} appears in its starting Area (Remember to gain <span class=es>1 Elder Sign</span>).</div>
                <div class=p>${ref(Devour)} ${cost("(Pre-Battle):")} The enemy player chooses and Eliminates one of his Monsters or Cultists in the Battle.</div>
                <div class=p>Spellbooks: ${reference(GC, Submerge)}, ${reference(GC, YhaNthlei)}</div>"""
            ),
        ))

        case $("GC", FirstDoomPhase.text) => requirement("Receive this Spellbook in the first Doom Phase.<br/>Receive <span class=es>1 Elder Sign.</span>")
        case $("GC", KillDevour1.text) => requirement("Kill and/or Devour an enemy Unit in a Battle.<br/><br/>* You may earn both Spellbooks in a single Battle, if you Kill and/or Devour 3 or more Units.")
        case $("GC", KillDevour2.text) => requirement("Kill and/or Devour 2 enemy Units in a Battle.<br/><br/>* You may earn both Spellbooks in a single Battle, if you Kill and/or Devour 3 or more Units.")
        case $("GC", AwakenCthulhu.text) => requirement("Awaken Cthulhu.")
        case $("GC", OceanGates.text) => requirement("Control 3 Gates in Ocean/sea Areas<br/>OR<br/>4 Gates exist in Ocean/sea Areas.")
        case $("GC", FiveSpellbooks.text) => requirement("This must be the last Faction Spellbook you receive.<br/>It must be taken during the Doom Phase.<br/>Receive <span class=es>1 Elder Sign.</span>")

        case $("GC", Dreams.name) => spellbook(Dreams.name, "Action: Cost 2", "Choose an Area containing an enemy’s Acolyte Cultist. Your enemy must Eliminate one of his Acolyte Cultists from that Area and replace it with one from your Pool.")
        case $("GC", Devolve.name) => spellbook(Devolve.name, "Ongoing", "After any player's Action, replace one or more of your Acolyte Cultists anywhere on the Map with Deep Ones from your Pool.")
        case $("GC", Absorb.name) => spellbook(Absorb.name, "Pre-Battle", "If a Shoggoth is present, Eliminate one or more of your Monsters or Cultists in the Battle. For each Unit so removed, add 3 dice to the Shoggoth's Combat for that Battle.")
        case $("GC", Regenerate.name) => spellbook(Regenerate.name, "Post-Battle", "Assign up to 2 Kill or Pain Battle results to the same Starspawn. If 2 Kills are applied, the Starspawn is Killed. On any other combination of Kill or Pain results, the Starspawn is only Pained.")
        case $("GC", Submerge.name) => spellbook(Submerge.name, "Action: Cost 1", "If Cthulhu is in an ocean or sea Area, remove him from the Map and place him on your Faction Card, along with any or all of your Units in the Area. Later, as a 0-cost Action, you may place Cthulhu, plus all accompanying Units, into any Area.")
        case $("GC", YhaNthlei.name) => spellbook(YhaNthlei.name, "Gather Power Phase", "During Gather Power, if Cthulhu is in play, gain 1 Power for each enemy-controlled Gate in an ocean or sea Area.")


        case $("CC") => faction(CC, "info:cc-background", Flight, "Ongoing", "All your units can fly (even Cultists). When moved, they can travel 2 Areas. They can fly over Areas containing enemy Units.",
            $(Madness), $(
            (Acolyte,       6, "1", "0", ""),
            (Nightgaunt,    3, "1", "0", s"""<div class=p>Spellbook: ${reference(CC, Abduct)}</div>"""),
            (FlyingPolyp,   3, "2", "1", s"""<div class=p>Spellbook: ${reference(CC, Invisibility)}</div>"""),
            (HuntingHorror, 2, "3", "2", s"""<div class=p>Spellbook: ${reference(CC, SeekAndDestroy)}</div>"""),
            (Nyarlathotep,  1, "10", "?", s"""
                <div class=p>${cost(s"How to Awaken ${Nyarlathotep.name}:")}</div>
                <div class=p>${cost("1)")} You must have a Controlled Gate.</div>
                <div class=p>${cost("2)")} Pay ${power(10)}. Nyarlathotep appears at the controlled Gate.</div>
                <div class=p>${combat} Equals the total of your own Faction Spellbooks plus the Faction Spellbooks of your opponent in the Battle.</div>
                <div class=p>${ref(Harbinger)} ${cost("(Post-Battle):")} If Nyarlathotep is in a Battle in which one or more enemy Great Old Ones are Pained or Killed, you receive Power equal to half the cost to Awaken those Great Old Ones. Per enemy Great Old One, you may choose to receive 2 Elder Signs instead of Power. Harbringer takes effect even if Nyarlathotep is Killed or Pained in the Battle himself.</div>
                <div class=p>Spellbooks: ${reference(CC, Emissary)}, ${reference(CC, ThousandForms)}</div>"""
            ),
        ))

        case $("CC", Pay4Power.text) => requirement("As your Action, pay 4 Power.*<br/><br/>* You may earn both these Spellbooks in a single Round by paying 10 Power.")
        case $("CC", Pay6Power.text) => requirement("As your Action, pay 6 Power.*<br/><br/>* You may earn both these Spellbooks in a single Round by paying 10 Power.")
        case $("CC", Gates3Power12.text) => requirement("Control three Gates OR have 12 Power.")
        case $("CC", Gates4Power15.text) => requirement("Control four Gates OR have 15 Power.")
        case $("CC", CaptureCultist.text) => requirement("Capture an enemy Cultist.")
        case $("CC", AwakenNyarlathotep.text) => requirement("Awaken Nyarlathotep.")

        case $("CC", Abduct.name) => spellbook(Abduct.name, "Pre-Battle", "Eliminate one or more Nightgaunts from the Battle. For each one Eliminated, your enemy must Eliminate one of his own Monsters or Cultists from the Battle.")
        case $("CC", Invisibility.name) => spellbook(Invisibility.name, "Pre-Battle", "Select one Monster or Cultist (from either Faction) for each Flying Polyp present and \"exempt\" it. The selected Unit does not participate in the rest of the Battle.")
        case $("CC", SeekAndDestroy.name) => spellbook(SeekAndDestroy.name, "Pre-Battle", "Immediately move any or all Hunting Horrors from any Area to the Battle Area.")
        case $("CC", Emissary.name) => spellbook(Emissary.name, "Post-Battle", "Unless an enemy Great Old One is involved in the Battle, a Kill applied to Nyarlathotep becomes a Pain. If Nyarlathotep cannot be Pained due to being surrounded, he is not Eliminated.")
        case $("CC", ThousandForms.name) => spellbook(ThousandForms.name, "Action: Cost 0", s"If Nyarlathotep is in play, roll 1d6. Your foes lose that much Power between them; they have 1 minute to decide how much each loses. If they cannot agree, you get the rolled number as Power added to your total. This spellbook cannot be used again this Action Phase.")
        case $("CC", Madness.name) => spellbook(Madness.name, "Post-Battle", "After all Pain results have been assigned, you, rather than the Units' owners, choose the Area(s) to which all Pained Units will go. You may apply these results in any order (rather than the normal 'attacker first, then defender'), but you must still follow all other rules. Do this even for Battles in which you did not participate.")


        case $("BG") => faction(BG, "info:bg-background", Fertility, "Ongoing", "You may Summon Monsters as an Unlimited Action.",
            $(BloodSacrifice), $(
            (Acolyte,       6, "1", "0/1", s"""<div class=p>${combat} 1 with ${reference(BG, Frenzy)}</div>"""),
            (Ghoul,         2, "1/0", "0", s"""
                <div class=p>${cost("Cost:")} 0 with ${reference(BG, ThousandYoung)}.</div>
                <div class=p>Spellbook: ${reference(BG, Necrophagy)}</div>"""
            ),
            (Fungi,         4, "2/1", "1", s"""
                <div class=p>${cost("Cost:")} 1 with ${reference(BG, ThousandYoung)}.</div>
                <div class=p>Spellbook: ${reference(BG, Ghroth)}</div>"""
            ),
            (DarkYoung,     3, "3/2", "2", s"""
                <div class=p>${cost("Cost:")} 2 with ${reference(BG, ThousandYoung)}.</div>
                <div class=p>Spellbook: ${reference(BG, RedSign)}</div>"""
            ),
            (ShubNiggurath, 1, "8", calc(g => { implicit val gg : Game = g; BG.gates.num + BG.cultists.num + BG.all(DarkYoung).num * BG.can(RedSign).??(1) }), s"""
                <div class=p>${cost(s"How to Awaken ${ShubNiggurath.name}:")}</div>
                <div class=p>${cost("1)")} You must have a Controlled Gate, and at least 2 Cultists on the Map &mdash; they can be in any Area(s).</div>
                <div class=p>${cost("2)")} Pay ${power(8)}.</div>
                <div class=p>${cost("3)")} Remove your 2 Cultists, then place Shub-Niggurath at your Controlled Gate.</div>
                <div class=p>${combat} Equals to the sum of your Controlled Gates and in-play Cultists. If you have The Red Sign, add another +1 for each Dark Young you have in play.</div>
                <div class=p>${ref(Avatar)} ${cost("(Action: Cost 1):")} Choose an Area and a Faction. Swap the location of Shub-Niggurath with that of a Monster or Cultist in the chosen Area. The owner of the chosen Faction chooses which Unit to relocate.</div>"""
            ),
        ))

        case $("BG", Spread4.text) => requirement("Have units in 4 Areas.")
        case $("BG", Spread6.text) => requirement("Have units in 6 Areas.")
        case $("BG", Spread8.text) => requirement("Have units in 8 Areas.")
        case $("BG", SpreadSocial.text) => requirement("Share Areas with all enemies. Gain 1 Power per enemy player.")
        case $("BG", EliminateTwoCultists.text) => requirement("As your Action, for a Round, Eliminate 2 of your Cultists from any Area(s) on the Map.")
        case $("BG", AwakenShubNiggurath.text) => requirement("Awaken Shub-Niggurath.")

        case $("BG", ThousandYoung.name) => spellbook(ThousandYoung.name, "Ongoing", "If Shub-Niggurath is in play, Ghouls, Fungi, and Dark Young cost 1 fewer Power each to Summon.")
        case $("BG", Frenzy.name) => spellbook(Frenzy.name, "Battle", "Your Cultists now have 1 Combat.")
        case $("BG", Necrophagy.name) => spellbook(Necrophagy.name, "Post-Battle", "Move any or all Ghouls (who did not partecipate in the Battle) from any Area to the Battle Area, even if your Faction was not involved in the Battle. For each Ghoul so moved, both sides in the Battle suffer an additional Pain result.")
        case $("BG", Ghroth.name) => spellbook(Ghroth.name, "Action: Cost 2", "Roll a die. If the roll is less than or equal to the number of Areas containing Fungi, your enemies must collectively Eliminate Cultists equal to the die roll. They have 1 minute to decide how to distribute these Eliminations. If time runs out, you choose for them. If the roll is greater than the number of Areas with Fungi, place 1 Acolyte from any Faction's pool anywhere on the map.")
        case $("BG", RedSign.name) => spellbook(RedSign.name, "Ongoing", "Dark Young can Create and Control Gates. Each Dark Young adds 1 to Shub-Niggurath's Combat and each provides 1 Power during the Gather Power Phase. They do not act as Cultists with respect to any other purpose.")
        case $("BG", BloodSacrifice.name) => spellbook(BloodSacrifice.name, "Doom Phase", "If Shub-Niggurath is in play during the Doom Phase, you can choose to Eliminate one of your Cultists (from anywhere on the map). If you do, gain <span class=es>1 Elder Sign.</span>")


        case $("YS") => faction(YS, "info:ys-background", Feast, "Gather Power Phase", "During Gather Power, you gain 1 Power for each Area containing both a Desecration Token and one or more of your units.",
            $(), $(
            (Acolyte,   6, "1",  "0", s"""<div class=p>Spellbook: ${reference(YS, Passion)}</div>"""),
            (Undead,    6, "1", "1-", s"""
                <div class=p>${combat} Roll 1 die less than the total Undead in the area.</div>
                <div class=p>Spellbook: ${reference(YS, Zingaya)}</div>"""),
            (Byakhee,   4, "2", "1+", s"""
                <div class=p>${combat} Roll 1 die more than the total Byakhee in the area.</div>
                <div class=p>Spellbook: ${reference(YS, Shriek)}</div>"""),
            (KingInYellow, 1, "4", "0", s"""
                <div class=p>${cost(s"How to Awaken the ${KingInYellow.name}:")}</div>
                <div class=p>${cost("1)")} You must have a Unit in an Area lacking a Gate.</div>
                <div class=p>${cost("2)")} Pay ${power(4)}. ${KingInYellow.name} appears in that Area.</div>
                <div class=p>${ref(Desecrate)} ${cost("(Action: Cost 2):")} If the King is in an Area with no Desecration Token, roll 1 die and compare to your total units in the Area (including the King). On a roll equal or less than your unit total, place a Desecration Token in the Area. If you succeed or fail, place a Monster or Cultist with a cost of 2 or less in the Area.</div>
                <div class=p>Spellbook: ${reference(YS, ScreamingDead)}</div>"""
            ),
            (Hastur, 1, "10", calc(g => { implicit val gg : Game = g; g.ritualCost }), s"""
                <div class=p>${cost(s"How to Awaken ${Hastur.name}:")}</div>
                <div class=p>${cost("1)")} You must have a Controlled Gate and the King in Yellow in the same area.</div>
                <div class=p>${cost("2)")} Pay ${power(10)}. ${Hastur.name} appears in the King's Area.</div>
                <div class=p>${combat} Equals the current Cost of a Ritual of Annihilation.</div>
                <div class=p>${ref(Vengeance)} ${cost("(Post-Battle):")} If Hastur is involved in a Battle, choose which Combat results are applied to which enemy Unit.</div>
                <div class=p>Spellbooks: ${reference(YS, ThirdEye)}, ${reference(YS, HWINTBN)}</div>"""
            ),
        ))

        case $("YS", Provide3Doom.text) => requirement("As your Action for a round, select another player.<br/>That player gains three Doom points.")
        case $("YS", AwakenKing.text) => requirement("Awaken the King in Yellow.")
        case $("YS", DesecrateAA.text) => requirement(s"Place a Desecration Token in an Area marked<br/>with the Glyph: <img src=${imageSource("sign-aa")} class=inline-glyph />")
        case $("YS", DesecrateOO.text) => requirement(s"Place a Desecration Token in an Area marked<br/>with the Glyph: <img src=${imageSource("sign-oo")} class=inline-glyph />")
        case $("YS", DesecrateWW.text) => requirement(s"Place a Desecration Token in an Area marked<br/>with the Glyph: <img src=${imageSource("sign-ww")} class=inline-glyph />")
        case $("YS", AwakenHastur.text) => requirement("Awaken Hastur. Also receive <span class=es>1 Elder Sign</span>.")

        case $("YS", Passion.name) => spellbook(Passion.name, "Ongoing", "When one or more of your Cultists are Eliminated by an enemy (Killed, Captured, etc.), gain 1 Power total.")
        case $("YS", Zingaya.name) => spellbook(Zingaya.name, "Action: Cost 1", "If Undead are in an Area with enemy Acolyte Cultists, your enemy must Eliminate an Acolyte Cultist. Then, place an Undead in the Area.")
        case $("YS", Shriek.name) => spellbook(Shriek.name, "Action: Cost 1", "Move any or all Byakhee from their current Area(s) to any one Area on the Map.")
        case $("YS", ScreamingDead.name) => spellbook(ScreamingDead.name, "Action: Cost 1", "Move the King in Yellow to an adjacent Area. Any Undead in the same Area can move with him for free. You may then take a second, different Action. You may NOT take He Who is Not to be Named as your second Action.")
        case $("YS", ThirdEye.name) => spellbook(ThirdEye.name, "Ongoing", "If Hastur is in play, the cost of Desecration is reduced to 1. If the Desecration succeeds, you also get 1 Elder Sign.")
        case $("YS", HWINTBN.name) => spellbook(HWINTBN.name, "Action: Cost 1", "Move Hastur to any Area containing a Cultist of any Faction. You may then take a second, different Action. You may NOT take The Screaming Dead as your second Action.")


        case $("SL") => slFactionOverlay(false, false)
        case $("SL", easierSBR : Boolean, energyNexusPreBattle : Boolean) => slFactionOverlay(easierSBR, energyNexusPreBattle)

        case $("SL", Pay3SomeoneGains3.text) => requirement("As your action spend 3 Power. Select another player.<br/>He gains 3 Power.")
        case $("SL", Pay3EverybodyGains1.text) => requirement("As your action spend 3 Power.<br/>Each other player gains 1 Power.")
        case $("SL", Pay3EverybodyLoses1.text) => requirement("As your action spend 3 Power.<br/>Each other player loses 1 Power.")
        // Easier SBR variants
        case $("SL", "Pay your last power") => requirement("Pay your last power.")
        case $("SL", "Pay your last 2 power") => requirement("Pay your last 2 power.")
        case $("SL", "Pay your last 3 power") => requirement("Pay your last 3 power.")

        case $("SL", Roll6DiceInBattle.text) => requirement("Roll 6 or more combat dice in a single Battle.")
        case $("SL", PerformRitual.text) => requirement("Perform a Ritual of Annihilation.")
        case $("SL", AwakenTsathoggua.text) => requirement("Awaken Tsathoggua.")

        case $("SL", Burrow.name) => spellbook(Burrow.name, "Ongoing", "After a Move Action in which you spend 2 or more Power moving Units, regain 1 Power.")
        case $("SL", EnergyNexus.name) => spellbook(EnergyNexus.name, "Ongoing", "Just before a Battle in an Area containing a Wizard, you may take one Action that originates in the Area for its normal Power cost. The Battle proceeds once that Action is finished, starting with Pre-Battle Spellbooks and abilities.")
        case $("SL", EnergyNexus.name, true) => spellbook(EnergyNexus.name, "Pre-Battle", "Before a Battle in an Area containing a Wizard, you may take one Action that originates in the Area for its normal Power cost. The Battle proceeds once that Action is finished.")
        case $("SL", AncientSorcery.name) => spellbook(AncientSorcery.name, "Action: Cost 1", "Remove a Serpent Man from the Map and place him on an enemy's Faction Card. You now have access to that Faction's Unique Ability until the end of the next Doom Phase. At that point, gain 1 Power and replace the Serpent Man anywhere on the Map. If a Faction's Unique Ability mentions a Great Old One, it is also considered to include Tsathoggua.")
        case $("SL", CaptureMonster.name) => spellbook(CaptureMonster.name, "Action: Cost 1", "Tsathoggua can Capture Enemy Monsters in the same manner as Cultists are Captured. They are sacrificed for 1 Power in the next Gather Power Phase.")
        case $("SL", DemandSacrifice.name) => spellbook(DemandSacrifice.name, "Pre-Battle", "If Tsathoggua is in play, your enemy chooses ONE of the following options before a Battle with you:<br/>1) You gain <span class=es>1 Elder Sign</span>.<br/>OR<br/>2) All of their Kill results against your Units in this Battle count as Pains instead.")
        case $("SL", CursedSlumber.name) => spellbook(CursedSlumber.name, "Action: Cost 1", "Remove your Controlled Gate and its Cultist from the map and place it on your Faction Card. This Gate and Cultist still provide Power and Doom points, but are immune to enemy abilities. As a Cost 1 Action, return the Gate and Cultist to any Area lacking a Gate. You may only have one Gate on your Faction Card at a time.")

        // Sleeper buff option overlays
        case $("SleeperEasierSBR") => spellbook("Easier Spellbook Requirements", "Variant", "The 3 power related Spellbook Requirements are changed from their current 'Pay 3 power, enemies gain/ lose power' to 'Pay your last power; Pay your last 2 power, and Pay your last 3 power.'")
        case $("SleeperEnergyNexusPreBattle") => spellbook("Energy Nexus - Pre Battle", "Variant", "Energy Nexus is changed from an interrupt that occurs before Pre-battle, to a standard Pre-battle power (for example, Cthulhu's Devour will trigger before Energy Nexus).")


        case $("WW") => faction(WW, "info:ww-background", Hibernate, "Action: Cost 0", "Add +1 Power to your total for each enemy Great Old One in play (but not more than your current Power). You can take no further Actions during this Action Phase. At the start of the next Gather Power Phase, do NOT lose your Power, but add it to your total.",
            $(IceAge, Herald), $(
            (Acolyte,   6, "1", "0", s"""<div class=p>Spellbook: ${reference(WW, Cannibalism)}</div>"""),
            (Wendigo,   4, "1", "1", s"""<div class=p>Spellbooks: ${reference(WW, Cannibalism)}, ${reference(WW, Howl)}</div>"""),
            (GnophKeh,  4, "?", "3", s"""
                <div class=p>${cost("Cost:")} Equals the number of Gnoph-Kehs in your Unit pool.</div>
                <div class=p>${reference(WW, Berserkergang)}</div>"""
            ),
            (RhanTegoth, 1, "6", "3", s"""
                <div class=p>${cost(s"How to Awaken ${RhanTegoth.name}:")}</div>
                <div class=p>${cost("1)")} Pay ${power(6)}.</div>
                <div class=p>${cost("2)")} ${RhanTegoth.name} appears in an Area containing the Windwalker Glyph.</div>
                <div class=p>${ref(Eternal)} ${cost("(Post-Battle):")} If ${RhanTegoth.name} receives a Pain or a Kill, you may pay 1 Power to cancel its effect on him. He can only receive one combat result per Battle.</div>"""
            ),
            (Ithaqua, 1, "6", "?", s"""
                <div class=p>${cost(s"How to Awaken ${Ithaqua.name}:")}</div>
                <div class=p>${cost("1)")} ${RhanTegoth.name} has been awakened (he need not be in play).</div>
                <div class=p>${cost("2)")} A Gate must exist in an Area marked with your Glyph. You need not control the Gate.</div>
                <div class=p>${cost("3)")} Pay ${power(6)} and replace the Gate with ${Ithaqua.name}.</div>
                <div class=p>${combat} Equal to half of your opponent's Doom, rounded up.</div>
                <div class=p>${ref(Ferox)} ${cost("(Ongoing):")} While ${Ithaqua.name} is in play, your Cultists cannot be captured by enemy Monsters or Terrors. They are still vulnerable to enemy Great Old Ones.</div>
                <div class=p>Spellbook: ${reference(WW, ArcticWind)}</div>"""
            ),
        ), setup = true)

        case $("WW", "Setup") => requirement("After everyone except Opener of the Way has set up: 8 Power, 6 Acolytes, and a Controlled Gate in one of the Areas marked with the Windwalker Glyph.")
        case $("WW", FirstPlayer.text) => requirement("You are the First Player.")
        case $("WW", OppositeGate.text) => requirement("A Gate exists in the Area marked with the Windwalker Glyph and in which you did not start.")
        case $("WW", AnytimeGainElderSigns.text) => requirement("Take this spellbook at any time. Gain <span class=es>1 Elder Sign</span> for each enemy player with 6 Spellbooks on their Faction Card, to a maximum of <span class=es>3 Elder Signs</span>.")
        case $("WW", AnotherFactionAllSpellbooks.text) => requirement("Another Faction has 6 Spellbooks on their Faction Card.")
        case $("WW", AwakenIthaqua.text) => requirement("Awaken Ithaqua.")
        case $("WW", AwakenRhanTegoth.text) => requirement("Awaken Rhan Tegoth.")

        case $("WW", Cannibalism.name) => spellbook(Cannibalism.name, "Post-Battle", "After all Battle results have been applied, if one or more enemy Units were killed, you may place a Wendigo or Acolyte from your Pool into the Battle Area. You may do this even if you were not involved in the Battle.")
        case $("WW", Howl.name) => spellbook(Howl.name, "Pre-Battle", "Before Battle, if any Wendigos are present, you may force the enemy to Retreat one Unit (of their choice) out of the Area to an adjacent Area. This is not a Pain - the Unit may be moved to an Area containing your Units.")
        case $("WW", Berserkergang.name) => spellbook(Berserkergang.name, "Post-Battle", "For each Gnoph-Keh assigned a Kill in Battle, the enemy must Eliminate 1 Monster or Cultist.")
        case $("WW", ArcticWind.name) => spellbook(ArcticWind.name, "Ongoing", "When Ithaqua uses Move Action, any or all your Units in the same Area can Move with him for no additional cost.")
        case $("WW", IceAge.name) => spellbook(IceAge.name, "Action: Cost 1", "Place or move your Ice Age token to any Area. When an enemy Faction takes any Action ending in the Ice Age Area, they must pay +1 Power.")
        case $("WW", Herald.name) => spellbook(Herald.name, "Doom Phase", "Pay 5 Power for Windwalker's Ritual of Annihilation, regardless of the number indicated on the Ritual track.")


        case $("OW") => owFactionOverlay(false, false)
        case $("OW", "Setup") => requirement("After all other players have set up: 8 Power, 6 Acolytes and a Controlled Gate in the empty Area of your choice.")
        case $("OW", cheapMutants : Boolean, yogCurseDie : Boolean) => owFactionOverlay(cheapMutants, yogCurseDie)

        case $("OW", EightGates.text) => requirement("There are 8 Gates on the Map.")
        case $("OW", TenGates.text) => requirement("There are 10 Gates on the Map.")
        case $("OW", TwelveGates.text) => requirement("There are 12 Gates on the Map.")
        case $("OW", UnitsAtEnemyGates.text) => requirement("You have Units in at least 2 Areas containing<br/>enemy-Controlled Gates.")
        // OpenerCheapMutants variant: same SBR with threshold raised to 3.
        case $("OW", "Units at 3 enemy gates") => requirement("You have Units in at least 3 Areas containing<br/>enemy-Controlled Gates.")
        case $("OW", LoseUnitInBattle.text) => requirement("Lose 1 of your own Units in Battle.")
        case $("OW", GooMeetsGoo.text) => requirement("Your Great Old One is in the same Area with<br/>an enemy Great Old One.")
        case $("OW", AwakenYogSothoth.text) => requirement("Awaken Yog-Sothoth.")

        case $("OW", TheyBreakThrough.name) => spellbook(TheyBreakThrough.name, "Ongoing", "You can Summon Monsters at enemy-Controlled and Abandoned Gates. You do not need to have any Units present in the Area.")
        case $("OW", TheyBreakThrough.name, true) => spellbook(TheyBreakThrough.name, "Ongoing", "You can Summon Monsters at enemy-Controlled and Abandoned Gates. You do not need to have any Units present in the Area.")
        case $("OW", MillionFavoredOnes.name) => spellbook(MillionFavoredOnes.name, "Post-Battle", "After Pains and Kills are resolved, replace any or all surviving Acolytes to Mutants, Mutants with Abominations, and Abominations with Spawns of Yog-Sothoth. You can replace a Spawn of Yog-Sothoth with as many Mutants as are in your Pool.")
        case $("OW", ChannelPower.name) => spellbook(ChannelPower.name, "Battle", "After rolling Battle dice, you may pay 1 Power to reroll all dice which were not Kills or Pains. You may do this more than once.")
        case $("OW", DreadCurse.name) => spellbook(DreadCurse.name, "Action: Cost 2", "Select an Area and roll 1 Battle die per Abomination and Spawn of Yog-Sothoth in play. Apply the results as Kills and Pains to enemy Factions in the Area. You choose which Faction receives which results, but they choose which of their Units receives each result. No Battle-type abilities apply. You choose to which Area each Unit is Pained, ignoring normal Pain rules.")
        case $("OW", DreadCurse.name, true) => spellbook(DreadCurse.name, "Action: Cost 2", "Select an Area and roll 1 Battle die per Abomination and Spawn of Yog-Sothoth in play. Apply the results as Kills and Pains to enemy Factions in the Area. You choose which Faction receives which results, but they choose which of their Units receives each result. No Battle-type abilities apply. You choose to which Area each Unit is Pained, ignoring normal Pain rules.<br/><br/>Also receive one battle die if Yog-Sothoth is in play. For each kill assigned to a Great Old One, receive 1 Elder Sign.")
        case $("OW", DragonAscending.name) => spellbook(DragonAscending.name, "Once Only", "Once during the game (at any time), set your Power to be equal to the current Power of one chosen enemy Faction.")
        case $("OW", DragonDescending.name) => spellbook(DragonDescending.name, "Once Only", "Once during the game when you perform a Ritual of Annihilation, you receive twice the normal Doom points.")

        // Opener Buff option overlays
        case $("OpenerCheapMutants") => spellbook("Cheap Mutants + Harder SBR", "Variant", "Mutants cost 1 power. Units at 2 enemy gates requires 3.")
        case $("OpenerYogCurseDie") => spellbook("Yog Curse Die + DC GOO ES", "Variant", "Yog Sothoth contributes 1 die to Dread Curse of Azazoth when in play. If an enemy Great Old One is killed by Dread Curse, Opener recives an Elder Sign.")

        // The Invasion buff option overlay
        case $("TINoFiendWithoutHighPriests") => spellbook("No Fiend at Setup without High Priests", "Variant", "The Invasion does not start with a Fiend in its Start Area, unless the High Priests option is also enabled for this game (semi-official rebalance).")

        // Sleeper buff option overlays
        case $("SleeperEasierSBR") => spellbook("Easier Spellbook Requirements", "Variant", "The 3 power related Spellbook Requirements are changed from their current 'Pay 3 power, enemies gain/ lose power' to 'Pay your last power; Pay your last 2 power, and Pay your last 3 power.'")
        case $("SleeperEnergyNexusPreBattle") => spellbook("Energy Nexus - Pre Battle", "Variant", "Energy Nexus is changed from an interrupt that occurs before Pre-battle, to a standard Pre-battle power (for example, Cthulhu's Devour will trigger before Energy Nexus).")

        // DS alternate spellbooks option overlay
        case $("DSAlternateSpellbooks") => spellbook("Daemon Sultan - Alternate Spellbooks", "", "<span class=ability-color>Traitors!</span>, <span class=ability-color>Fiendish Growth</span>, and <span class=ability-color>Undirected Energy</span> are replaced with:<br/><br/><span class=ability-color>Omnipotence</span> <span class=cost-color>(Action Cost: 1)</span><br/>Flip this spellbook facedown. Move any of your Avatars in play to any number of Area(s) adjacent to a Chaos Gate.<br/><br/><span class=ability-color>Fiendish Spawn</span> <span class=cost-color>(Pre-Battle)</span><br/>Flip this spellbook facedown. If Avatar Antithesis is present in a Battle, place Monsters or Acolytes equal to half of 8 minus the Azathoth marker's position, rounded up, from your pool into the Antithesis Area for free.<br/><br/><span class=ability-color>Directed Energy</span> <span class=cost-color>(Post-Battle)</span><br/>Flip this spellbook facedown. After Pains and Kills are resolved, if Avatar Thesis is in a Battle and survived, gain Power equal to half of the Azathoth marker's position, rounded up.")


        case $("AN") => anFactionOverlay(false)
        case $("AN", "Setup") => requirement("8 Power, 6 Acolytes, and a Controlled Gate in any Area containing no game symbol. Set up after all factions except Tcho-Tcho, Windwalker, and Opener. You may place the Gate in an Area with one of Yellow Sign's three Spellbook Glyphs, but not in another faction's Start Area.")
        case $("AN", altSB : Boolean) => anFactionOverlay(altSB)

        case $("AN", CathedralAA.text) => requirement(s"A Cathedral is in an Area marked with this Glyph: <img src=${imageSource("sign-aa")} class=inline-glyph />")
        case $("AN", CathedralOO.text) => requirement(s"A Cathedral is in an Area marked with this Glyph: <img src=${imageSource("sign-oo")} class=inline-glyph />")
        case $("AN", CathedralWW.text) => requirement(s"A Cathedral is in an Area marked with this Glyph: <img src=${imageSource("sign-ww")} class=inline-glyph />")
        case $("AN", CathedralNG.text) => requirement(s"A Cathedral is in an Area without<br/>any of these Glyphs: <img src=${imageSource("sign-aa")} class=inline-glyph /><img src=${imageSource("sign-oo")} class=inline-glyph /><img src=${imageSource("sign-ww")} class=inline-glyph />")
        case $("AN", GiveWorstMonster.text) => requirement("As your Action, each enemy Summons their lowest cost Monster at their Controlled Gate for free.")
        case $("AN", GiveBestMonster.text) => requirement("As your Action, each enemy Summons their highest cost Monster at their Controlled Gate for free.")

        case $("AN", Brainless.name) => spellbook(Brainless.name, "Ongoing", "Reanimated now cost 1 Power to Summon. They may only Move, Capture, or declare Battle if they share an Area with one or more of your non-Reanimated Units.")
        case $("AN", Festival.name) => spellbook(Festival.name, "Ongoing", "Un-Men now cost 0 Power to Summon. When you Summon an Un-Man, also select an enemy to gain 1 Power.")
        case $("AN", Extinction.name) => spellbook(Extinction.name, "Ongoing", "Yothans now cost 3 Power to Summon. When a Yothan is Killed or Eliminated, remove it permanently from the game.")
        case $("AN", UnholyGround.name) => spellbook(UnholyGround.name, "Post Battle", "If there is a Cathedral in the Battle Area, you may choose to remove a Cathedral from anywhere. If you do, an enemy Great Old One in the Battle must be eliminated by its owner.")
        case $("AN", Consecration.name) => spellbook(Consecration.name, "Doom Phase", "When you perform a Ritual of Annihilation, gain <span style=es>1 Elder Sign</span> if at least one Cathedral is in play. If all four Cathedrals are in play, gain <span style=es>2 Elder Signs</span> instead.")
        case $("AN", WorshipServices.name) => spellbook(WorshipServices.name, "Gather Power Phase", "Gain 1 Power for each Cathedral that shares an Area with an enemy Gate. Those enemies each gain 1 Power.")
        // Alt Ancients (AA) replacement spellbooks
        case $("AN", HolyGround.name) => spellbook(HolyGround.name, "Ongoing", "Only In the Action Phase, your Cathedrals now count as 3 Cost Great Old One Units with 0 Combat. They cannot be assigned a Pain, Moved or Retreated but can be Killed like any other Unit.")
        case $("AN", Sanguinessence.name) => spellbook(Sanguinessence.name, "Ongoing", "Any time you Kill 1 or more enemy Units in or adjacent to an Area with a Cathedral, gain 1 Doom. If you Killed any Great Old Ones in this manner, Gain an Elder Sign instead (ONLY the Elder Sign — no Doom is gained when the Elder Sign triggers).")
        case $("AN", Crusade.name) => spellbook(Crusade.name, "Ongoing", "Declaring Battle against a player with equal or more Power than you costs 0 (zero) Power.")

            case $("DS") => dsFactionOverlay(false)
            case $("DS", "Setup") => requirement("Start with 4 Power and no units on the map. Your Start Area is the first spot in which you place an Acolyte. All your spellbooks get flipped face-down when activated — each Doom Phase, flip them all face-up again.")
            case $("DS", altSB : Boolean) => dsFactionOverlay(altSB)

            case $("DS", OneLarvaEach.text) => requirement("You have one of each Larva type in play.")
            case $("DS", AbandonedGateGP.text) => requirement("An abandoned Gate is on the Map during Gather Power Phase.")
            case $("DS", PowerDoomOffer.text) => requirement("During any Doom Phase, you declare that each other player chooses whether to receive 1 Power or 1 Doom. You gain everything they gain.")
            case $("DS", AwakenAvatarThesis.text) => requirement("Awaken Avatar Thesis.")
            case $("DS", AwakenAvatarAntithesis.text) => requirement("Awaken Avatar Antithesis.")
            case $("DS", AwakenAvatarSynthesis.text) => requirement("Awaken Avatar Synthesis.")

            case $("DS", Psychosis.name) => spellbook(Psychosis.name, "Action: Cost 0", "You must have an Acolyte in your pool. Select an area that has no units from any faction. Place an acolyte from your pool there. During each Doom phase, flip ALL your face-down faction spellbooks face-up again.")
            case $("DS", CosmicRuler.name) => spellbook(CosmicRuler.name, "Post-Battle", "When any Avatar is choosen to recieve a Kill or Elimination, instead you can Eliminate another Avatar in its stead, from anywhere on the map.")
            case $("DS", AnimateMatter.name) => spellbook(AnimateMatter.name, "Action: Cost 1", "Flip this Spellbook face down. Move a controlled Chaos Gate from its Area to an adjacent Area, taking its Cultist along. You cannot move the Gate to another player’s Start Area. If the new Area has an existing physical Gate, replace that Gate with the Chaos Gate.")
            case $("DS", ChaosGateSB.name) => spellbook(ChaosGateSB.name, "Action: Cost 1", "Flip this Spellbook face down, then place a Chaos Gate in any area without a Gate.")
            case $("DS", Consummation.name) => spellbook(Consummation.name, "Action: Cost 1", "Flip this spellbook face-down. Then flip one of your face-down faction spellbooks face-up again, permitting its re-use this turn.")
            case $("DS", FiendishGrowth.name) => spellbook(FiendishGrowth.name, "Action: Cost 1", "Flip this spellbook face down if Avatar Antithesis is in play. Place 1 free Monster or Acolyte from your pool in Avatar Antithesis' Area per Faction with Units in that Area, including yours.")
            case $("DS", Traitors.name) => spellbook(Traitors.name, "Action: Cost 1", "Flip this Spellbook face down. Replace your controlled Chaos Gate with a Normal Gate, and replace its Controlling Cultist with another player's Cultist from his Pool. Your cultist returns to your Pool. If you have no other Units in the Area, gain an Elder Sign.")
            case $("DS", UndirectedEnergy.name) => spellbook(UndirectedEnergy.name, "Action: Cost 1", "Flip this spellbook face-down if Avatar Thesis is in play. Gain 1 Power per faction with units in Avatar Thesis' area, including yours.")

            // DS Alternate spellbook overlays
            case $("DS", Omnipotence.name) => spellbook(Omnipotence.name, "Action: Cost 1", "Flip this spellbook facedown. Move any of your Avatars in play to any number of Area(s) adjacent to a Chaos Gate.")
            case $("DS", FiendishSpawn.name) => spellbook(FiendishSpawn.name, "Pre-Battle", "Flip this spellbook facedown. If Avatar Antithesis is present in a Battle, place Monsters or Acolytes equal to half of 8 minus the Azathoth marker's position, rounded up, from your pool into the Antithesis Area for free.")
            case $("DS", DirectedEnergy.name) => spellbook(DirectedEnergy.name, "Post-Battle", "Flip this spellbook facedown. After Pains and Kills are resolved, if Avatar Thesis is in a Battle and survived, gain Power equal to half of the Azathoth marker's position, rounded up.")


        case $(_, MaoCeremony.name) => spellbook(MaoCeremony.name, "Ongoing", "At the end of Gather Power, after Power has been added (i.e., before Determine First Player), you may choose to sacrifice 1 or more of your own Cultists, adding 1 Power apiece to your total.")
        case $(_, Recriminations.name) => spellbook(Recriminations.name, "Action: Cost 1", "Remove any spellbook (including this one) from your Faction Card and replace it with another available spellbook.")
        case $(_, Shriveling.name) => spellbook(Shriveling.name, "Pre-Battle", "Select an enemy Monster or Cultist in the Battle. That Unit is Eliminated, and the owner receives Power equal to the Unit's cost.")
        case $(_, StarsAreRight.name) => spellbook(StarsAreRight.name, "Ongoing", "During the Doom Phase, if you turn in Elder Signs for Doom points, you also immediately receive Power equal to their face value.")
        case $(_, UmrAtTawil.name) => spellbook(UmrAtTawil.name, "Ongoing", "Gates now cost you 2 Power to Build.")
        case $(_, Undimensioned.name) => spellbook(Undimensioned.name, "Action: Cost 2", "Rearrange your Units among their Areas as you see fit. You may completely empty an Area, but you may not move to any new Areas.")


        case $("Ghast") => loyaltyCard(GhastCard.name, GhastCard.quantity, GhastCard.cost, GhastCard.combat, "Pay 2 Doom to obtain this Loyalty Card, plus place all 4 Ghasts at your controlled Gate(s).", "Hordeling", "Ongoing", "When you spend 2 Power to Summon Ghasts, all Ghasts in your pool are immediately placed on the map at any Gate(s) you control.")
        case $("Gug") => loyaltyCard(GugCard.name, GugCard.quantity, GugCard.cost, GugCard.combat, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Gug at your controlled Gate.", "Clumsy", "Ongoing", "A Gug cannot Capture a Cultist.")
        case $("Shantak") => loyaltyCard(ShantakCard.name, ShantakCard.quantity, ShantakCard.cost, ShantakCard.combat, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Shantak at your controlled Gate.", "Horror Steed", "Ongoing", "When Moving a Shantak, it can reach any Area on the Map. Additionally, the Shantak may carry one of your Cultists along for free.")
        case $("Voonith") => loyaltyCard(VoonithCard.name, VoonithCard.quantity, VoonithCard.cost, VoonithCard.combat, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Voonith at your controlled Gate.", "Vicious", "Post-Battle", "For each Kill scored fewer than the number of Vooniths in the Battle, add 1 Kill. (Example: 2 Vooniths in Battle, roll 1 Kill = add 1 extra for total of 2; roll no Kills = add 2 Kills.)")

        case $("Star Vampire") => loyaltyCard(StarVampireCard.name, StarVampireCard.quantity, StarVampireCard.cost, StarVampireCard.combat, "Pay 2 Doom to obtain this Loyalty Card, plus place 1 Star Vampire at your controlled Gate.", "Vampirism", "Ongoing", "Roll each Star Vampire's combat dice separately. Each Pain rolled drains 1 Power from the enemy Faction. Each Kill rolled drains 1 Doom from the enemy Faction. Drained points transfer to you immediately. If the enemy lacks Power or Doom, you get nothing. Pains and Kills still count toward your Battle results.")

        case $("Dimensional Shambler") => loyaltyCard(DimensionalShamblerCard.name, DimensionalShamblerCard.quantity, DimensionalShamblerCard.cost, DimensionalShamblerCard.combat, "Pay 2 Doom to obtain this Loyalty Card, then place 1 Dimensional Shambler onto your Faction Card.", "Walk Between Worlds", "Ongoing", "When Summoning a Dimensional Shambler, place it onto your Faction Card. After any Action (by any player), you may place one or more Dimensional Shamblers from your Faction Card into any Area. Once placed, Dimensional Shamblers remain on the Map (until Killed or otherwise Eliminated).")
        case $("Gnorri") => loyaltyCard(GnorriCard.name, GnorriCard.quantity, GnorriCard.cost, GnorriCard.combat, "Pay 2 Doom to obtain this Loyalty Card, then place 1 Gnorri at your Controlled Gates.", "Grottos", "Doom Phase", "Having 2 Gnorri in play earns 1 extra Doom point during the Doom Phase; having 3 Gnorri in play earns 2 extra Doom points instead.")

        // ── NEW TERRORS ──
        case $("Dhole") => loyaltyCard("Dhole", 1, 4, 5, "Pay 2 Doom + 2 Power. Place at your Controlled Gate.", "Planetary Destruction", "Post-Battle", "If the Dhole is Killed or Eliminated in Battle, its owner earns 2 Elder Signs. The opponent also receives the owner's choice of either 2 Doom or 2 Power.")
        case $("Great Race of Yith") => loyaltyCard("Great Race of Yith", 1, 4, 3, "Pay 2 Doom + 2 Power. Place at your Controlled Gate.", "Possession", "Ongoing and Gather Power Phase", "Can Capture an enemy Cultist in its Area regardless of any enemy Units, Great Old Ones, or Windwalker's Ferox ability. During the Gather Power Phase, if in play, its owner earns 1 additional Power per Captured Cultist (beyond the normal 1 Power per owned Cultist).")
        case $("Quachil Uttaus") => loyaltyCard("Quachil Uttaus", 1, 4, 1, "Pay 2 Doom + 2 Power. Place at your Controlled Gate.", "Dust to Dust", "Post-Battle", "When an enemy Unit is Killed or Eliminated in a Battle involving Quachil Uttaus, that Unit's owner must choose one option: (1) permanently remove one of their lost units from the game, OR (2) the Quachil Uttaus owner receives an Elder Sign.")
        case $("The Shadow Pharaoh") => loyaltyCard("The Shadow Pharaoh", 1, 4, 2, "Pay 2 Doom + 2 Power (CC: 0 Doom, others gain 1 ES). Place at your Controlled Gate.", "Hebephrenia", "Ongoing", "Gates cannot be Controlled by any Faction in the Shadow Pharaoh's Area. When it enters an Area, any occupying Unit immediately Abandons the Gate. (Yog-Sothoth unaffected.)")
        case $("Hound of Tindalos") => loyaltyCard("Hound of Tindalos", 1, 4, 4, "Pay 2 Doom + 2 Power (Terror). Place at ANY Gate on the map.", "Cronophage", "Ongoing", "Cannot perform Move Action by itself. Moves for free whenever you Move any other Unit, teleporting directly from an Area with a Gate to another Area with a Gate – neither need be Controlled by you or anyone.<br><br><b>Angles of Time</b> (Ongoing): Cannot be assigned a Kill in Battle. However, if ever in an Area without a Gate (due to Pain, gate destruction/movement, etc.), it is Eliminated. Also Eliminated if it cannot be Pained due to enemy presence in adjacent Areas per normal Pain rules.")
        case $("Brown Jenkin") => loyaltyCard("Brown Jenkin", 1, 2, 0, "Pay 2 Doom + 2 Power. Place at your Controlled Gate.", "Loathsome Titter", "Gather Power Phase", "If Brown Jenkin shares an area with an enemy-controlled Gate during Gather Power, gain 2 Power plus 1 more Power per enemy Cultist in the area.<br><br><b>Familiar</b> (Ongoing): If Brown Jenkin is killed or eliminated, as soon as you have at least 2 Power, pay 2 Power and place Brown Jenkin at your Controlled Gate. This doesn't count as an Action and is not optional.")
        case $("Elder Shoggoth") => loyaltyCard("Elder Shoggoth", 1, 4, 2, "Pay 2 Doom + 2 Power. Place at your Controlled Gate.", "Prime Cause", "Post-Battle", "In a Battle involving Elder Shoggoth, choose any of your Units (including it) and replace with any Unit from your Pool. You can gain a previously Awakened Faction GOO but must fulfill other requirements (e.g., Cthulhu needs his Start Area + gate). If replacing Elder Shoggoth itself, pay nothing and no enemy gains reward. Otherwise: (1) Pay half the new Unit's Power cost rounded down. (2) If new Unit is a Terror, enemy gains 1 Doom. (3) If new Unit is a Great Old One, enemy gains 1 Elder Sign.")

        // ── NEW MONSTERS ──
        case $("Moonbeast") => loyaltyCard("Moonbeast", 4, 2, 0, "Pay 2 Doom. Place onto enemy Spellbook.", "Blasphemous Obeisance", "Ongoing", "When Summoned, place on an enemy's Faction Spellbook. While there, that Spellbook cannot be used (it still counts for other purposes such as Unlimited Battle, and winning the game). Next Doom Phase, remove all Moonbeasts from enemy Spellbooks and place them into any Map Areas with a Controlled Gate(s). A victim can prematurely return a Moonbeast to the Map by spending 1 Doom point at any time (not counting as an Action).<br/><br/>Blocking the following Spellbooks will have the following exceptions to the block effects:<br/>Submerge: Still allows Unsubmerge.<br/>Cursed Slumber: Allows return to map.<br/>Red Sign: Does not force Dark Young to abandon gates they control.<br/>Ancient Sorcery: Does not immediately return Serpent Men to map. If Sleeper is already hibernated, does not activate Sleeper or deduct hibernation power bonus.<br/>Ice Age: Marker remains, power penalty is blocked.")
        case $("Giant Blind Albino Penguins") => loyaltyCard("Giant Blind Albino Penguins", 2, 1, -2, "Pay 2 Doom. Place at Controlled Gate.", "Laughingstock", "Pre-Battle", "Move one or more Penguins to any Battle area, even if you're not involved. If you are in the Battle, the Penguin fights for you. If not, you choose which side it joins, and it belongs to that player until battle's end.")
        case $("Elder Thing") => loyaltyCard("Elder Thing", 3, 2, 2, "Pay 2 Doom. Place at Controlled Gate.", "Mind Control", "Ongoing", "If an Elder Thing shares an Area with an enemy Great Old One, the latter may not use its Special Ability.")
        case $("Leng Spider") => loyaltyCard("Leng Spider", 3, 2, 1, "Pay 2 Doom. Place at Controlled Gate.", "Bloodthirst", "Ongoing", "If a Leng Spider is involved in a Battle, you may exchange two Pain results for a Kill before results are assigned. You may do this once per Leng Spider in the Battle. Each use may be applied to your results OR your opponent's.")
        case $("Satyr") => loyaltyCard("Satyr", 3, 2, 1, "Pay 2 Doom. Place 1 Satyr + 1 Acolyte.", "Fecund", "Ongoing", "When you summon a Satyr, also place an Acolyte Cultist from your Pool into the same Area.")
        case $("Servitor of the Outer Gods") => loyaltyCard("Servitor of the Outer Gods", 3, 2, -1, "Pay 2 Doom. Choose an enemy faction to receive this card and its units. Summon cost: 1 Power each.", "Adulation", "Ongoing", "You may not Summon any Monsters except Servitors if any Servitors remain in your Pool. (You may still place other Monsters via abilities or means other than the Summon Action.)")
        case $("Insects from Shaggai") => loyaltyCard("Insects from Shaggai", 3, 2, 0, "Pay 2 Doom. Place in any Area.", "Mind Parasite", "Ongoing", "All Acolyte Cultists not on a Gate who share an Area with an Insect from Shaggai are Controlled by you during the Action Phase for limited purposes: (1) Only you can Move them; (2) They fight on your side in Battle. They don't benefit from any Faction's Spellbooks. They can only be Captured by you if their true Faction permits it and cannot be Captured by their true Faction (though they could be targeted by a Spellbook or Killed in battle). These Cultists are not Controlled by you during Gather Power or Doom Phases \u2013 they provide Power and Doom to their true Faction.")

        // ── iGOO overlays — no-param (setup menu ? click) ──
        case $("Byatis") => loyaltyCardIGOO(ByatisCard.name, "" + ByatisCard.cost, "" + ByatisCard.combat, false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Byatis in the Area containing the Gate.", "Toad of Berkeley", "Ongoing", "Byatis cannot Move nor be moved by movement-type abilities (like Arctic Winds or Submerge). He can still be Pained. During the Doom Phase, if no enemy Units are in his Area, receive 1 Elder Sign.", "Byatis survives a Battle in which at least one enemy Unit is Killed", "God of Forgetfulness", "Action: Cost 1", "Select all enemy Cultists in an Area adjacent to Byatis; those Cultists are moved into Byatis's Area.")
        case $("Abhoth") => loyaltyCardIGOO(AbhothCard.name, "" + AbhothCard.cost, "Equals Filth Tokens in play", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Abhoth in the Area containing the Gate.", "Filth", "Action: Cost 1", "Place a Filth Token in any Area. Filth Tokens act as Combat 0 Monsters belonging to Abhoth's Faction but never Move nor take Actions. They can be Killed or Pained normally and are affected by Spellbooks/abilities.", "EITHER your Faction has 4+ different Monster types in play (including Filth) OR 8+ total Monsters in play (including Filth)", "The Brood", "Ongoing", "Gates in Areas containing Filth Tokens don't count during the Doom Phase. Does not apply to Abhoth's Faction.")
        case $("Daoloth") => loyaltyCardIGOO("Daoloth", "6", "0", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Daoloth in the Area containing the Gate.", "Cosmic Unity", "Pre-Battle", "In a Battle involving Daoloth, choose one enemy Great Old One – it rolls no Combat dice (it still gets its Battle Ability, if any).", "A Great Old One is Killed anywhere on the Map", "Interdimensional", "Ongoing", "When Daoloth enters an Area without a Gate, immediately place a Gate there.")
        case $("Nyogtha") => loyaltyCardIGOO("Nyogtha", "6", "4 attacking / 1 defending", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Nyogtha in the Area containing the Gate.", "From Below", "Ongoing", "Nyogtha is two Units. Any Common Action involving one can be applied simultaneously to the other at no extra cost. When one Moves, so may the other. When one Captures a Cultist, so may the other. If Battle is declared in one's Area, you can also declare Battle in the other's Area for free. You only lose the Loyalty Card if both Nyogtha Units are Killed.", "Nyogtha survives a Battle against an enemy Great Old One", "Nightmare Web", "Ongoing", "If one Nyogtha Unit is in your Pool, you can Awaken it for 2 Power, placing it in any Area where you have a Unit.")
        case $("Tulzscha") => loyaltyCardIGOO("Tulzscha", "4", "1", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Tulzscha in the Area containing the Gate.", "Undying Flame", "Gather Power Phase", "At end of Gather Power Phase, gain 1 Doom if at least one Faction has more Doom than you, gain 1 Elder Sign if at least one Faction has more Elder Signs than you, gain 1 Power if at least one Faction has more Power than you.", "As an Action, each enemy Faction gains 2 Power", "Ceremony of Annihilation", "Doom Phase", "When performing a Ritual of Annihilation, you may choose to pay nothing and instead EARN Power equal to the current Ritual of Annihilation marker position, then advance the marker 1 step. You earn no extra Doom points nor Elder Signs.")
        case $("Y'Golonac") => loyaltyCardIGOO("Y'Golonac", "2", "1", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 2 Power, and place Y'Golonac in the Area containing the Gate.", "Orifices", "Post-Battle", "If Y'Golonac is Killed in Battle, select a surviving enemy Terror, Monster, or Cultist – replace it with Y'Golonac and give the Loyalty Card to that player. If no enemies survived, Y'Golonac dies normally and the card returns to the general Pool.", "You have just received Y'Golonac as a result of his Orifices ability", "The Revelations", "Doom Phase", "Every player except you gets 1 Elder Sign. This is not optional.")
        case $("Yig") => loyaltyCardIGOO("Yig", "4", "2", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Yig in the Area containing the Gate.", "Snakebite", "Post-Battle", "If any of your Cultists are killed in a Battle, the enemy receives 1 extra Kill result.", "Remove a Controlled Gate from the map.", "Messenger of Yig", "Doom Phase", "Each Doom Phase, every other faction decides whether to donate 1 Power to you. For each faction that doesn't, you gain 1 Doom.")
        case $("Mother Hydra") => loyaltyCardIGOO("Mother Hydra", "4", "6 minus enemy Units (min 1)", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Mother Hydra in the Area containing the Gate.", "The Agony Sting", "Action: Cost 1", "Choose any Ocean Area. All enemy Cultists must move to adjacent Land Areas.", "No GOOs in Ocean, or an enemy has no GOOs in Ocean.", "The Zygote", "Action: Cost 1", "Place each Acolyte from Pool onto the board, one at a time.")
        case $("Father Dagon") => loyaltyCardIGOO("Father Dagon", "4", "2 land / 6 ocean", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Father Dagon in the Area containing the Gate.", "Tsunami", "Action: Cost 1", "Choose a Land Area adjacent to Ocean. All Cultists must move to adjacent Ocean Areas.", "Have 8 Units in Ocean Areas.", "The Innsmouth Look", "Doom Phase", "Remove one Acolyte permanently. Gain 6 Power. Not optional.")
        case $("Cthugha") => loyaltyCardIGOO("Cthugha", "6 minus GOO cost", "Matches enemy GOO combat", false, "Replace your GOO with Cthugha. If cost is negative, gain Power.", "Fire Vampires", "Post-Battle", "Spare killed enemies for 1 Power each.", "Kill an enemy GOO in Battle.", "Firestorm", "Post-Battle", "When you spare a killed enemy, also gain 1 Elder Sign.")
        case $("Ghatanothoa") => loyaltyCardIGOO("Ghatanothoa (IGOO)", "4", "Enemy Cultists on map", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Ghatanothoa in the Area containing the Gate.", "Mummify", "Action: Cost 1", "Enemy Cultists sharing Area with Ghatanothoa are Mummified.", "Fewer than 6 total Gates and Cultists on the map at the Doom Phase, or pay 4 Power.", "Execration of Mu", "Ongoing", "Mummify is now instant/ongoing.")
        case $("The Bloated Woman") => loyaltyCardIGOO("The Bloated Woman", "4", "1", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place the Bloated Woman in the Area containing the Gate.", "The Velvet Fan", "Post-Battle", "Choose one Killed or Eliminated enemy Monster or Cultist and place it on this card.", "Have all 6 Faction Spellbooks.", "Disaster Looms", "Gather Power Phase", "Controlled Gates earn 1 Elder Sign instead of 2 Power.")
        case $("Azathoth") => loyaltyCardIGOO("Azathoth", "1d6+2 (8+ Power)", "Glyph position on Doom track", false, "Roll 1d6+2, lose that much Power. Enemies choose die faces. Place glyph on sum.", "Daemon Sultan", "Ongoing", "If Azathoth is assigned a Kill, roll 1 die. Lower marker by that amount. If 0, Azathoth is Killed.", "Every Faction must have a GOO in play.", "Nuclear Chaos", "Action: Cost 0", "All players roll 1d6. Highest gets Power, lowest gets ES. Owner may adjust +/-1.")
        case $("Atlach-Nacha") => loyaltyCardIGOO("Atlach-Nacha", "6", "4", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Atlach-Nacha in the Area containing the Gate.", "Spinnerets", "Action: Cost 1", "If Atlach-Nacha is in an Area that is lacking a Web Token, place one there.", "Place 6 Web Tokens in 6 different Areas.", "Cosmic Web", "Immediate", "Your Faction wins the game immediately.")
        case $("Bokrug") => loyaltyCardIGOO("Bokrug", "" + BokrugCard.cost, "" + BokrugCard.combat, false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Bokrug in the Area containing the Gate.", "Ghosts of Ib", "Ongoing", "If Bokrug is killed, you do not lose this Loyalty Card. Instead, place Bokrug's figure on this card. At the end of the next Doom Phase, return Bokrug to any Area of the Map that does not contain any enemy Units. If there are no such areas, Bokrug remains on this card until the next Doom Phase.", "Give Bokrug to another player.", "Doom that Came to Sarnath", "Doom Phase", "An enemy chooses a unit to eliminate or an Elder Sign to discard.")
        case $("Gla'aki") => loyaltyCardIGOO("Gla'aki (IGOO)", "6", "0", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Gla'aki in the Area containing the Gate.", "Tomb Herd", "Gather Power", "Gain Power equal to cultists in your pool.", "Reach 0 power during action phase before any other faction.", "Green Decay", "Gather Power", "Captured enemy cultists give ES instead of Power.")
        // ── NEW IGOOs (menu overlays — 2-param: name + spellbook boolean) ──
        case $("Yig", _ : Boolean) => loyaltyCardIGOO("Yig", "4", "2", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Yig in the Area containing the Gate.", "Snakebite", "Post-Battle", "Your Cultists are now poisonous. If any of your Cultists are killed in a Battle, the enemy receives 1 extra Kill result (he only takes 1 extra Kill regardless of how many Cultists die).", "Remove a Controlled Gate from the map (Cultist does not die).", "Messenger of Yig", "Doom Phase", "Each Doom Phase, every other faction decides whether to donate 1 Power to you. For each faction that doesn't, you gain 1 Doom.")
        case $("Mother Hydra", _ : Boolean) => loyaltyCardIGOO("Mother Hydra", "4", "6 minus the number of enemy Units in the Area (minimum 1)", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Mother Hydra in the Area containing the Gate.", "The Agony Sting", "Action: Cost 1", "Choose any Ocean Area. All enemy Cultists in that Area must be moved into adjacent Land Areas by their owners (your Cultists are immune). In a dispute over who moves first, you decide.", "Have no Great Old Ones in the Ocean, or an enemy has no Great Old Ones in the Ocean.", "The Zygote", "Action: Cost 1", "Place each Acolyte Cultist from your Pool onto the board, one at a time, each to any Area where you have a Unit or Gate.")
        case $("Father Dagon", _ : Boolean) => loyaltyCardIGOO("Father Dagon", "4", "2 on Land, 6 in an Ocean Area", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Father Dagon in the Area containing the Gate.", "Tsunami", "Action: Cost 1", "Choose a Land Area adjacent to an Ocean Area. All Cultists in the Area must be moved into adjacent Ocean Areas by their owners (this includes your Cultists). In a dispute over who moves first, you decide.", "Have 8 Units in Ocean Areas.", "The Innsmouth Look", "Doom Phase", "During the Doom Phase, remove one of your Acolyte Cultists from the map and out of the game permanently. Gain 6 Power. This is not optional.")
        case $("Cthugha", _ : Boolean) => loyaltyCardIGOO("Cthugha", "6 minus your GOO's Awakening Cost (if negative, gain Power)", "Equals the Combat of an enemy Great Old One in the Battle (your choice). If none are present, Cthugha's Combat is 0.", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay Power equal to 6 minus your Great Old One's Awakening Cost. Replace your Great Old One with Cthugha.", "Fire Vampires", "Post-Battle", "If Cthugha is involved in a Battle, after all Kill results are assigned, you may choose to &quot;spare&quot; one or more Killed enemy Units, by reducing their loss to a Pain instead. For each Killed enemy Unit you spare in this way, you gain 1 Power.", "Kill an enemy Great Old One in Battle.", "Firestorm", "Post-Battle", "If Cthugha is involved in a Battle, when you spare a Killed enemy, you also receive 1 Elder Sign.")
        case $("Ghatanothoa", _ : Boolean) => loyaltyCardIGOO("Ghatanothoa (IGOO)", "4", "Equal to the number of Cultists your opponent has on the Map", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Ghatanothoa in the Area containing the Gate.", "Mummify", "Action: Cost 1", "Any enemy Acolyte Cultists sharing an Area with Ghatanothoa are immediately &quot;Mummified.&quot; Lay Mummified Cultist figures on their sides. Such Cultists cannot use the Move Action, do not participate in Battle, and produce no Power during the next Gather Power Phase. During the Doom Phase, stand any Mummified Cultists back up. (A Mummified Cultist can be Captured. If a Cultist Controlled a Gate before becoming Mummified, it retains Control of that Gate.)", "Fewer than 6 total Gates and Cultists on the map at the Doom Phase, or pay 4 Power.", "Execration of Mu", "Ongoing", "The Mummify ability is no longer an Action. It now occurs instantly when any enemy Cultist shares an Area with Ghatanothoa.")
        case $("The Bloated Woman", _ : Boolean) => loyaltyCardIGOO("The Bloated Woman", "4", "1", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place the Bloated Woman in the Area containing the Gate.<br>Crawling Chaos (CC): Pay 3 Power at a Controlled Gate. Each other Faction receives 1 Elder Sign.", "The Velvet Fan", "Post-Battle", "After any Battle involving the Bloated Woman, choose one Killed or Eliminated enemy Monster or Cultist and place it on this card; that Unit is considered to be out of play. If a Unit is later Recruited or Summoned from this card, its owner pays its Power cost directly to you. Units remain on this card if the Bloated Woman is Killed or Eliminated — they may still be Recruited or Summoned from this card, but no one will be paid Power for this while she is out of play. If she is later returned to play, her controller will receive payments as described above. There is no limit to the number of Units you may have on this card.", "Have all 6 Faction Spellbooks.", "Disaster Looms", "Gather Power Phase", "Your Controlled Gates now earn 1 Elder Sign instead of 2 Power. They still earn 1 Doom during the Doom Phase.")
        case $("Bokrug", _ : Boolean) => loyaltyCardIGOO("Bokrug", "" + BokrugCard.cost, "" + BokrugCard.combat, false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Bokrug in the Area containing the Gate.", "Ghosts of Ib", "Ongoing", "If Bokrug is killed, you do not lose this Loyalty Card. Instead, place Bokrug's figure on this card. At the end of the next Doom Phase, return Bokrug to any Area of the Map that does not contain any enemy Units. If there are no such areas, Bokrug remains on this card until the next Doom Phase.", "Give Bokrug to another player.", "Doom that Came to Sarnath", "Doom Phase", "Choose one: an enemy chooses a monster or cultist of yours to eliminate, OR an enemy chooses one of your elder signs to discard.")
        case $("Bokrug", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Bokrug", "" + BokrugCard.cost, "" + BokrugCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Bokrug in the Area containing the Gate.", "Ghosts of Ib", "Doom Phase", "During the Doom Phase, if Bokrug is NOT on the map, place Bokrug in any Area without enemy Units. No gate or own-unit required.", "Give Bokrug to another player.", "Doom that Came to Sarnath", "Doom Phase", "Choose one: an enemy chooses a monster or cultist of yours to eliminate, OR an enemy chooses one of your elder signs to discard.", facedown)
        case $("Gla'aki", _ : Boolean) => loyaltyCardIGOO("Gla'aki (IGOO)", "6", "0", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Gla'aki in the Area containing the Gate.", "Tomb Herd", "Gather Power Phase", "During Gather Power, BEFORE captured cultists are returned, count Cultists in your Pool and gain that much Power.", "Reach 0 Power during the Action Phase before any other faction.", "Green Decay", "Gather Power Phase", "Captured enemy Cultists give Elder Signs instead of Power during Gather Power.")
        case $("Gla'aki", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Gla'aki (IGOO)", "6", "0", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Gla'aki in the Area containing the Gate.", "Tomb Herd", "Gather Power Phase", "During Gather Power, BEFORE captured cultists are returned, count Cultists in your Pool and gain that much Power.", "Reach 0 Power during the Action Phase before any other faction.", "Green Decay", "Gather Power Phase", "Captured enemy Cultists give Elder Signs instead of Power during Gather Power.", facedown)
        case $("Atlach-Nacha", _ : Boolean) => loyaltyCardIGOO("Atlach-Nacha", "6", "4", false, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Atlach-Nacha in the Area containing the Gate.", "Spinnerets", "Action: Cost 1", "If Atlach-Nacha is in an Area that is lacking a Web Token, place one there.", "Place 6 Web Tokens in 6 different Areas.", "Cosmic Web", "Immediate", "Your Faction wins the game immediately.")
        case $("Atlach-Nacha", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Atlach-Nacha", "6", "4", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Atlach-Nacha in the Area containing the Gate.", "Spinnerets", "Action: Cost 1", "If Atlach-Nacha is in an Area that is lacking a Web Token, place one there.", "Place 6 Web Tokens in 6 different Areas.", "Cosmic Web", "Immediate", "Your Faction wins the game immediately.", facedown)
        case $("Azathoth", _ : Boolean) => loyaltyCardIGOO("Azathoth", "1d6+2 (8+ Power required)", "Equal to the position of the Azathoth Glyph on the Doom track", false, "1. You must have 8+ Power and your Great Old One at your Controlled Gate.<br>2. Roll 1d6+2, lose that much Power.<br>3. All enemies choose and reveal a die face (1-6). Each receives Power equal to their choice. Player(s) with lowest score lose 2 Doom.<br>4. Total all dice. Place Azathoth glyph on that spot on the Doom track. Combat equals glyph position.", "Daemon Sultan", "Ongoing", "If Azathoth is assigned a Kill in Battle, roll 1 die. Lower the Azathoth marker by the amount shown on the die. If the marker reaches 0, Azathoth is Killed.", "Every Faction must have a Great Old One in play.", "Nuclear Chaos", "Action: Cost 0", "Every player rolls 1d6. Player(s) with the highest roll gain Power equal to their die roll. Player(s) with the lowest roll gain that many Elder Signs. Azathoth's owner may add or subtract 1 from their own die roll. Flip this spellbook face down until next turn.")
        // Faction card variants with spellbook state
        case $("Yig", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Yig", "4", "2", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Yig in the Area containing the Gate.", "Snakebite", "Post-Battle", "Your Cultists are now poisonous. If any of your Cultists are killed in a Battle, the enemy receives 1 extra Kill result (he only takes 1 extra Kill regardless of how many Cultists die).", "Remove a Controlled Gate from the map (Cultist does not die).", "Messenger of Yig", "Doom Phase", "Each Doom Phase, every other faction decides whether to donate 1 Power to you. For each faction that doesn't, you gain 1 Doom.", facedown)
        case $("Mother Hydra", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Mother Hydra", "4", "6 minus the number of enemy Units in the Area (minimum 1)", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Mother Hydra in the Area containing the Gate.", "The Agony Sting", "Action: Cost 1", "Choose any Ocean Area. All enemy Cultists in that Area must be moved into adjacent Land Areas by their owners (your Cultists are immune). In a dispute over who moves first, you decide.", "Have no Great Old Ones in the Ocean, or an enemy has no Great Old Ones in the Ocean.", "The Zygote", "Action: Cost 1", "Place each Acolyte Cultist from your Pool onto the board, one at a time, each to any Area where you have a Unit or Gate.", facedown)
        case $("Father Dagon", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Father Dagon", "4", "2 on Land, 6 in an Ocean Area", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Father Dagon in the Area containing the Gate.", "Tsunami", "Action: Cost 1", "Choose a Land Area adjacent to an Ocean Area. All Cultists in the Area must be moved into adjacent Ocean Areas by their owners (this includes your Cultists). In a dispute over who moves first, you decide.", "Have 8 Units in Ocean Areas.", "The Innsmouth Look", "Doom Phase", "During the Doom Phase, remove one of your Acolyte Cultists from the map and out of the game permanently. Gain 6 Power. This is not optional.", facedown)
        case $("Cthugha", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Cthugha", "6 minus your GOO's Awakening Cost (if negative, gain Power)", "Equals the Combat of an enemy Great Old One in the Battle (your choice). If none are present, Cthugha's Combat is 0.", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay Power equal to 6 minus your Great Old One's Awakening Cost. Replace your Great Old One with Cthugha.", "Fire Vampires", "Post-Battle", "If Cthugha is involved in a Battle, after all Kill results are assigned, you may choose to &quot;spare&quot; one or more Killed enemy Units, by reducing their loss to a Pain instead. For each Killed enemy Unit you spare in this way, you gain 1 Power.", "Kill an enemy Great Old One in Battle.", "Firestorm", "Post-Battle", "If Cthugha is involved in a Battle, when you spare a Killed enemy, you also receive 1 Elder Sign.", facedown)
        case $("Ghatanothoa", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Ghatanothoa (IGOO)", "4", "Equal to the number of Cultists your opponent has on the Map", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Ghatanothoa in the Area containing the Gate.", "Mummify", "Action: Cost 1", "Any enemy Acolyte Cultists sharing an Area with Ghatanothoa are immediately &quot;Mummified.&quot; Lay Mummified Cultist figures on their sides. Such Cultists cannot use the Move Action, do not participate in Battle, and produce no Power during the next Gather Power Phase. During the Doom Phase, stand any Mummified Cultists back up. (A Mummified Cultist can be Captured. If a Cultist Controlled a Gate before becoming Mummified, it retains Control of that Gate.)", "Fewer than 6 total Gates and Cultists on the map at the Doom Phase, or pay 4 Power.", "Execration of Mu", "Ongoing", "The Mummify ability is no longer an Action. It now occurs instantly when any enemy Cultist shares an Area with Ghatanothoa.", facedown)
        case $("The Bloated Woman", spellbook : Boolean, facedown : Boolean, capturedCount : Int, capturedList : String, spriteList : String) => loyaltyCardIGOO("The Bloated Woman", "4", "1", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place the Bloated Woman in the Area containing the Gate.<br>Crawling Chaos (CC): Pay 3 Power at a Controlled Gate. Each other Faction receives 1 Elder Sign.", "The Velvet Fan", "Post-Battle", "After any Battle involving the Bloated Woman, choose one Killed or Eliminated enemy Monster or Cultist and place it on this card; that Unit is considered to be out of play. If a Unit is later Recruited or Summoned from this card, its owner pays its Power cost directly to you. Units remain on this card if the Bloated Woman is Killed or Eliminated — they may still be Recruited or Summoned from this card, but no one will be paid Power for this while she is out of play. If she is later returned to play, her controller will receive payments as described above. There is no limit to the number of Units you may have on this card.", "Have all 6 Faction Spellbooks.", "Disaster Looms", "Gather Power Phase", "Your Controlled Gates now earn 1 Elder Sign instead of 2 Power. They still earn 1 Doom during the Doom Phase.", facedown, bloatedWomanHeldHtml(spriteList))
        case $("The Bloated Woman", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("The Bloated Woman", "4", "1", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place the Bloated Woman in the Area containing the Gate.<br>Crawling Chaos (CC): Pay 3 Power at a Controlled Gate. Each other Faction receives 1 Elder Sign.", "The Velvet Fan", "Post-Battle", "After any Battle involving the Bloated Woman, choose one Killed or Eliminated enemy Monster or Cultist and place it on this card; that Unit is considered to be out of play. If a Unit is later Recruited or Summoned from this card, its owner pays its Power cost directly to you. Units remain on this card if the Bloated Woman is Killed or Eliminated — they may still be Recruited or Summoned from this card, but no one will be paid Power for this while she is out of play. If she is later returned to play, her controller will receive payments as described above. There is no limit to the number of Units you may have on this card.", "Have all 6 Faction Spellbooks.", "Disaster Looms", "Gather Power Phase", "Your Controlled Gates now earn 1 Elder Sign instead of 2 Power. They still earn 1 Doom during the Doom Phase.", facedown)
        case $("Azathoth", spellbook : Boolean, facedown : Boolean, glyphPos : Int) => loyaltyCardIGOO("Azathoth", "1d6+2 (8+ Power required)", "Equal to the position of the Azathoth Glyph on the Doom track" + (if (glyphPos > 0) "<br><span class=cost-color>Current Combat: " + glyphPos + "</span>" else ""), spellbook, "1. You must have 8+ Power and your Great Old One at your Controlled Gate.<br>2. Roll 1d6+2, lose that much Power.<br>3. All enemies choose and reveal a die face (1-6). Each receives Power equal to their choice. Player(s) with lowest score lose 2 Doom.<br>4. Total all dice. Place Azathoth glyph on that spot on the Doom track. Combat equals glyph position.", "Daemon Sultan", "Ongoing", "If Azathoth is assigned a Kill in Battle, roll 1 die. Lower the Azathoth marker by the amount shown on the die. If the marker reaches 0, Azathoth is Killed.", "Every Faction must have a Great Old One in play.", "Nuclear Chaos", "Action: Cost 0", "Every player rolls 1d6. Player(s) with the highest roll gain Power equal to their die roll. Player(s) with the lowest roll gain that many Elder Signs. Azathoth's owner may add or subtract 1 from their own die roll. Flip this spellbook face down until next turn.", facedown)
        case $("Azathoth", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO("Azathoth", "1d6+2 (8+ Power required)", "Equal to the position of the Azathoth Glyph on the Doom track", spellbook, "1. You must have 8+ Power and your Great Old One at your Controlled Gate.<br>2. Roll 1d6+2, lose that much Power.<br>3. All enemies choose and reveal a die face (1-6). Each receives Power equal to their choice. Player(s) with lowest score lose 2 Doom.<br>4. Total all dice. Place Azathoth glyph on that spot on the Doom track. Combat equals glyph position.", "Daemon Sultan", "Ongoing", "If Azathoth is assigned a Kill in Battle, roll 1 die. Lower the Azathoth marker by the amount shown on the die. If the marker reaches 0, Azathoth is Killed.", "Every Faction must have a Great Old One in play.", "Nuclear Chaos", "Action: Cost 0", "Every player rolls 1d6. Player(s) with the highest roll gain Power equal to their die roll. Player(s) with the lowest roll gain that many Elder Signs. Azathoth's owner may add or subtract 1 from their own die roll. Flip this spellbook face down until next turn.", facedown)

    case $("Dimensional Shambler") => loyaltyCard(DimensionalShamblerCard.name, DimensionalShamblerCard.quantity, DimensionalShamblerCard.cost, DimensionalShamblerCard.combat, "Pay 2 Doom to obtain this Loyalty Card, then place 1 Dimensional Shambler onto your Faction Card.", "Walk Between Worlds", "Ongoing", "When Summoning a Dimensional Shambler, place it onto your Faction Card. After any Action (by any player), you may place one or more Dimensional Shamblers from your Faction Card into any Area. Once placed, Dimensional Shamblers remain on the Map (until Killed or otherwise Eliminated).")
    case $("High Priest") => loyaltyCard(HighPriestCard.name, HighPriestCard.quantity, HighPriestCard.cost, HighPriestCard.combat, "The High Priest is a new type of Cultist, it is Recruited like an Acolyte. Each High Priest generates 1 Power during the Gather Power Phase, can Create and Control a Gate, and can be Captured.", "Unspeakable Oath", "Ongoing", "At the end of any player's Action (even if it is not your turn), Sacrifice your High Priest (return him to your Pool) and gain 2 Power. This may also be done during the Gather Power and Doom Phases.")

        // Round 8 Bug 40: third parameter (facedown : Boolean) added for Infernal Pact strikethrough
        case $("Byatis", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO(ByatisCard.name, "" + ByatisCard.cost, "" + ByatisCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Byatis in the Area containing the Gate.", "Toad of Berkeley", "Ongoing", "Byatis may not Move, nor can he be moved with movement-type abilities (such as Arctic Winds or Submerge). He can still be Pained. If there are no enemy Units in Byatis' Area during the Doom Phase, earn 1 Elder Sign.", "Byatis survives a Battle in which at least one enemy Unit is Killed", "God of Forgetfulness", "Action: Cost 1", "Select all enemy Cultists in an Area adjacent to Byatis. Those Cultists are moved into Byatis' Area.", facedown)
        case $("Abhoth", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO(AbhothCard.name, "" + AbhothCard.cost, "Equals the number of Filth Tokens in play (0-12)", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Abhoth in the Area containing the Gate.", "Filth", "Action: Cost 1", "Place a Filth Token in any Area.", "Choose One: EITHER your Faction has 4+ different Monster types in play, including Filth Tokens, OR Your faction has 8+ total Monsters in play, including Filth Tokens", "The Brood", "Ongoing", "Gates in Areas containing Filth Tokens do not count during the Doom phase. Does not apply to Abhoth's Faction.", facedown)
        case $("Daoloth", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO(DaolothCard.name, "" + DaolothCard.cost, "" + DaolothCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Daoloth in the Area containing the Gate.", "Cosmic Unity", "Pre-Battle", "In a Battle involving Daoloth, choose one enemy Great Old One. It rolls no Combat dice (it still gets its Battle Ability, if any).", "A Great Old One is Killed (anywhere on the map)", "Interdimensional", "Ongoing", "When Daoloth enters an Area without a Gate, immediately place a Gate there.", facedown)
        case $("Nyogtha", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO(NyogthaCard.name, "" + NyogthaCard.cost, "4 if Nyogtha's Faction declared the Battle, 1 if not.", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place all Nyogtha Units from your Pool to the Area containing the Gate.", "From Below", "Ongoing", "Nyogtha is two Units. Any Common Action involving one of these Units can be applied simultaneously to the other as part of the same Action and at no extra cost. When one Nyogtha Unit Moves, so may the other. When one Captures a Cultist, so may the other. If Battle is declared in one's Area, you can also declare a Battle in the other's Area, for free. You only lose this Loyalty Card if both Nyogtha Units have been Killed.", "Nyogtha survives a Battle against an enemy Great Old One", "Nightmare Web", "Ongoing", "If one of the Nyogtha Units is in your pool, you can Awaken it for 2 Power, placing it in any Area in which you have at least one Unit.", facedown)
        case $("Tulzscha", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO(TulzschaCard.name, "" + TulzschaCard.power, "" + TulzschaCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Tulzscha in the Area containing the Gate.", "Undying Flame", "Gather Power Phase", "At the end of the Gather Power Phase: gain 1 Doom if any Faction has more Doom than you; gain 1 Elder Sign if any Faction has more Elder Signs than you; gain 1 Power if any Faction has more Power than you.", "As an Action, each enemy Faction gains 2 Power.", "Ceremony of Annihilation", "Doom Phase", "When you perform a Ritual of Annihilation, you may choose to pay nothing and instead EARN Power equal to the current Ritual marker position, then advance the marker 1 step. You earn no extra Doom or Elder Signs.", facedown)
        case $("Y'Golonac", spellbook : Boolean, facedown : Boolean) => loyaltyCardIGOO(YgolonacCard.name, "" + YgolonacCard.power, "" + YgolonacCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 2 Power, place Y'Golonac in the Area containing the Gate.", "Orifices", "Post-Battle", "If Y'Golonac is Killed in a Battle, select a surviving enemy Terror, Monster, or Cultist. Replace it with Y'Golonac, then give Y'Golonac's Loyalty Card to that player. If no enemies survived, Y'Golonac dies normally (placing this Loyalty Card in the general Pool).", "You have just received Y'Golonac as a result of his Orifices ability.", "The Revelations", "Doom Phase", "Every player except you gets 1 Elder Sign. This is not optional.", facedown)
        // Backwards compatibility: old overlays without facedown parameter
        case $("Byatis", spellbook : Boolean) => loyaltyCardIGOO(ByatisCard.name, "" + ByatisCard.cost, "" + ByatisCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Byatis in the Area containing the Gate.", "Toad of Berkeley", "Ongoing", "Byatis may not Move, nor can he be moved with movement-type abilities (such as Arctic Winds or Submerge). He can still be Pained. If there are no enemy Units in Byatis' Area during the Doom Phase, earn 1 Elder Sign.", "Byatis survives a Battle in which at least one enemy Unit is Killed", "God of Forgetfulness", "Action: Cost 1", "Select all enemy Cultists in an Area adjacent to Byatis. Those Cultists are moved into Byatis' Area.")
        case $("Abhoth", spellbook : Boolean) => loyaltyCardIGOO(AbhothCard.name, "" + AbhothCard.cost, "Equals the number of Filth Tokens in play (0-12)", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Abhoth in the Area containing the Gate.", "Filth", "Action: Cost 1", "Place a Filth Token in any Area.", "Choose One: EITHER your Faction has 4+ different Monster types in play, including Filth Tokens, OR Your faction has 8+ total Monsters in play, including Filth Tokens", "The Brood", "Ongoing", "Gates in Areas containing Filth Tokens do not count during the Doom phase. Does not apply to Abhoth's Faction.")
        case $("Daoloth", spellbook : Boolean) => loyaltyCardIGOO(DaolothCard.name, "" + DaolothCard.cost, "" + DaolothCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place Daoloth in the Area containing the Gate.", "Cosmic Unity", "Pre-Battle", "In a Battle involving Daoloth, choose one enemy Great Old One. It rolls no Combat dice (it still gets its Battle Ability, if any).", "A Great Old One is Killed (anywhere on the map)", "Interdimensional", "Ongoing", "When Daoloth enters an Area without a Gate, immediately place a Gate there.")
        case $("Nyogtha", spellbook : Boolean) => loyaltyCardIGOO(NyogthaCard.name, "" + NyogthaCard.cost, "4 if Nyogtha's Faction declared the Battle, 1 if not.", spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 6 Power, and place all Nyogtha Units from your Pool to the Area containing the Gate.", "From Below", "Ongoing", "Nyogtha is two Units. Any Common Action involving one of these Units can be applied simultaneously to the other as part of the same Action and at no extra cost. When one Nyogtha Unit Moves, so may the other. When one Captures a Cultist, so may the other. If Battle is declared in one's Area, you can also declare a Battle in the other's Area, for free. You only lose this Loyalty Card if both Nyogtha Units have been Killed.", "Nyogtha survives a Battle against an enemy Great Old One", "Nightmare Web", "Ongoing", "If one of the Nyogtha Units is in your pool, you can Awaken it for 2 Power, placing it in any Area in which you have at least one Unit.")
        case $("Tulzscha", spellbook : Boolean) => loyaltyCardIGOO(TulzschaCard.name, "" + TulzschaCard.power, "" + TulzschaCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 4 Power, and place Tulzscha in the Area containing the Gate.", "Undying Flame", "Gather Power Phase", "At the end of the Gather Power Phase: gain 1 Doom if any Faction has more Doom than you; gain 1 Elder Sign if any Faction has more Elder Signs than you; gain 1 Power if any Faction has more Power than you.", "As an Action, each enemy Faction gains 2 Power.", "Ceremony of Annihilation", "Doom Phase", "When you perform a Ritual of Annihilation, you may choose to pay nothing and instead EARN Power equal to the current Ritual marker position, then advance the marker 1 step. You earn no extra Doom or Elder Signs.")
        case $("Y'Golonac", spellbook : Boolean) => loyaltyCardIGOO(YgolonacCard.name, "" + YgolonacCard.power, "" + YgolonacCard.combat, spellbook, "1. Your Controlled Gate is in an Area with your Great Old One.<br>2. Pay 2 Power, place Y'Golonac in the Area containing the Gate.", "Orifices", "Post-Battle", "If Y'Golonac is Killed in a Battle, select a surviving enemy Terror, Monster, or Cultist. Replace it with Y'Golonac, then give Y'Golonac's Loyalty Card to that player. If no enemies survived, Y'Golonac dies normally (placing this Loyalty Card in the general Pool).", "You have just received Y'Golonac as a result of his Orifices ability.", "The Revelations", "Doom Phase", "Every player except you gets 1 Elder Sign. This is not optional.")


        // ── Library at Celaeno: Silence Token overlay ──
        case $("SilenceToken", _ : Boolean) => tomeOverlay("Silence Token", "",
            "Spend to activate the Custodian or the Librarian.")

        // ── Library at Celaeno: Tome Info overlay ──
        case $("LibraryTomeInfo", _ : Boolean) => tomeOverlay("Library Tomes", "",
            "Library Tomes act as neutral Spellbooks. When you Control a Gate in an Area with a Tome, take possession of that Area's Library Tome. It may be used as a standard Spellbook.<br><br>" +
            "If you lose Control of the Tome's Gate, the Tome is considered Overdue but remains in your possession. Library Tomes may only be returned to the Map by Satisfying the Librarian's Agony.<br><br>" +
            "They cannot be otherwise voluntarily relinquished, and the player cannot be forced to return them if they choose to lose Doom or Units instead.<br><br>" +
            "When a Tome is relinquished and returned to its slot, it is immediately acquired by the Faction currently Controlling its respective Gate, if any.")

        // ── Library at Celaeno: Hint Card overlay ──
        case $("LibraryHintCard", _ : Boolean) => libraryHintCard()

        // ── Library at Celaeno: Custodian and Librarian overlays ──
        case $("Custodian", _ : Boolean) => mapUnitOverlay("Custodian",
            "<div class='p nt black-border'>Spend a silence token. Place the Custodian in any Area. Roll the Agony Die. " +
            "If the Custodian stays in the same Area, add +1 to the Agony die result, for this roll only. " +
            "The Activating player assigns the Agony result between the Factions present in the Custodian's Area. " +
            "Those Factions can satisfy one Agony for each of their Units in the Area that they move to the Oubliette, " +
            "and must satisfy as much of the Custodian's Agony as possible.</div>" +
            "<div class='p nt black-border'>No player may perform the Control Gate Action in the Custodian's Area. " +
            "However, if a Gate is already Controlled when the Custodian is Moved into its Area, that Gate may remain Controlled.</div>",
            "Agony Die faces: 1, 2, 2, 3, 3, 4")

        case $("Librarian", _ : Boolean) => mapUnitOverlay("Librarian",
            "<div class='p nt black-border'>The Librarian may only be Activated if at least one enemy Faction has an Overdue Library Tome. " +
            "Spend a silence token. Place the Librarian in any Area. " +
            "Roll the Agony Die. If the Librarian stays in the same Area, add +1 to the Agony die result, for this roll only. " +
            "The Activating player assigns the Agony result between the Factions present in the Librarian's Area. " +
            "Those Factions can satisfy one Agony for each of their Units in the Area of their choice that they Eliminate, " +
            "for each point of Doom they choose to lose, or for each Overdue Tome they return to its slot, " +
            "and must satisfy as much of the Librarian's Agony as possible.</div>" +
            "<div class='p nt black-border'>No player may perform the Control Gate Action in the Librarian's Area. " +
            "However, if a Gate is already Controlled when the Librarian is Moved into its Area, that Gate may remain Controlled.</div>",
            "Agony Die faces: 1, 2, 2, 3, 3, 4")

        // Yuggoth map icon overlays (Laboratory, Brain Cylinder, Slime Mold, Green
        // Pyramid, Watcher, Dice Glyph) live in infoYuggoth(), not here — infoMain's
        // generated match method is already at the JVM's 64KB bytecode-per-method limit.

        // Library Tomes
        case $("Barrier of Naach-Tith", faceUp : Boolean) => tomeOverlay("Barrier of Naach-Tith", "Always Active",
            "When an enemy declares Battle against the holder, the attacker must pay one of:<br>" +
            "• Release a Captured Cultist (any faction's) back to its owner's Pool<br>" +
            "• Discard an Elder Sign<br>" +
            "• Discard a Silence Token<br><br>" +
            "If none can be paid, the Battle is blocked.", faceUp)

        case $("Guardian under the Lake", faceUp : Boolean) => tomeOverlay("Guardian under the Lake", "Action: Cost 1 (flippable)",
            "Choose an Archway region containing enemy units. Move all units of one enemy faction " +
            "from that Archway to another Archway region. Flips face-down after use. " +
            "You may flip it face-up again (and reuse it) by releasing a Captured Cultist back to its owner's Pool, discarding an Elder Sign, or discarding a Silence Token. It also flips in the next Doom Phase.", faceUp)

        case $("Larvae of the Outer Gods", faceUp : Boolean) => tomeOverlay("Larvae of the Outer Gods", "Action: Cost 1 (flippable)",
            "If any opponent has more Power than you, gain 1 Elder Sign. " +
            "Flips face-down after use. " +
            "You may flip it face-up again (and reuse it) by releasing a Captured Cultist back to its owner's Pool, discarding an Elder Sign, or discarding a Silence Token. It also flips in the next Doom Phase.", faceUp)

        case $("Yr and the Nhhngr", faceUp : Boolean) => tomeOverlay("Yr and the Nhhngr", "Action: Cost 1 (flippable)",
            "If any opponent has more Doom than you, choose one:<br>" +
            "• Place 1 Monster from your Pool at a Controlled Gate (no additional cost)<br>" +
            "• Gain 2 Power (net +1 after the 1 Power cost)<br><br>" +
            "Flips face-down after use. You may flip it face-up again (and reuse it) by releasing a Captured Cultist back to its owner's Pool, discarding an Elder Sign, or discarding a Silence Token. It also flips in the next Doom Phase.", faceUp)

        // Tombstalker (TS): faction info card showing Death March ability, units (TombHerd, DeepTendril, Gla'aki)
        case $("TS") => faction(TS, "info:ts-background", DeathMarch, "Ongoing",
            "Increment the Death's Head each time an enemy Unit dies in any Battle. In the Doom Phase, spend 1 Death's Head to place a Tomb-Herd in any Area; repeat as much as possible. Then reset the Death's Head to 0.",
            $(ElevenRevelations, Hecatomb, Undulate), $(
            (Acolyte,    6, "1",   "0", s""""""),
            (TombHerd,   6, "2",   "3", s"""<div class=p>The first Tomb-Herd in an Area has 3 Combat. Any others have 0 Combat.</div><div class=p>Spellbook: ${reference(TS, GraspingDead)}</div>"""),
            (DeepTendril, 3, "3", "1-3", s"""<div class=p>Combat: 1, +1 if Gla'aki is in the same Area, +1 if in an Ocean/Sea Area.</div><div class=p>Spellbook: ${reference(TS, Oleaginous)}</div>"""),
            (Glaaki,     1, "7",   calc(g => { implicit val gg : Game = g; 2 * TS.onMap(DeepTendril).not(Zeroed).num }), s"""<div class=p>Spellbooks: ${reference(TS, Oleaginous)}, ${reference(TS, GreenDecay)}</div><div class=p><span class=ability-color>How to Awaken Tombstalker Gla'aki:</span></div><div class=p>1) You must Control a Gate in an Ocean/Sea Area</div><div class=p>2) Pay 7 Power (you may also spend Death's Head as Power)</div><div class=p>3) Gla'aki appears in that Area</div><div class=p>${combat} Equals double the number of Deep Tendrils in play.</div><div class=p><span class=ability-color>Shepherd of the Crypt</span> (Gather Power) Gain 1 Power for each Tomb-Herd in an Area of your choice.</div>""")
        ), setup = true)

        // Tombstalker (TS): spellbook requirement info card overlays
        case $("TS", TSAwakenGlaaki.text) => requirement("Awaken Tombstalker Gla'aki.")
        case $("TS", TSTombHerdKilled.text) => requirement("A Tomb-Herd is Killed in Battle.")
        case $("TS", TSRollKill.text) => requirement("Roll a Kill in a Battle.")
        case $("TS", TSRoll3Pains.text) => requirement("Roll 3 or more Pains in a single Battle.")
        case $("TS", TSGlaakiBattlesGOO.text) => requirement("Tombstalker Gla'aki is in a Battle with an enemy Great Old One.")
        case $("TS", TSRitualOrEnemyGate.text) => requirement("Perform a Ritual of Annihilation OR Control a Gate in an enemy faction's starting Area.")

        // Tombstalker (TS): setup overlay
        case $("TS", "Setup") => requirement("Before Ancients, place 6 Acolytes and a Controlled Gate in any Ocean/Sea Area lacking a Faction Glyph. Place the Death's Head Counter at 0 on the Doom Track. Start with 8 Power. Stack your Eleven Tomes of Gla'aki in ascending order (I to XI).")

        // Tombstalker (TS): spellbook info card overlays
        case $("TS", ElevenRevelations.name) => spellbook(ElevenRevelations.name, "Action: Cost 1", "Give an enemy your topmost Cursed Tome (I-XI) which they place on their Faction Sheet.")
        case $("TS", Oleaginous.name) => spellbook(Oleaginous.name, "Post-Battle", "Any Pains applied to Tombstalker Gla'aki and Deep Tendrils instead become Retreats (you can move them to any adjacent Areas, regardless of the presence of enemy Units).")
        case $("TS", GraspingDead.name) => spellbook(GraspingDead.name, "Action: Cost 1 Power or 2 Death's Head", "Resolve a Battle in each Area containing a Tomb-Herd and enemy Units, with you as the attacker, for free. Only your Tomb-Herd participate in the Battle.")
        case $("TS", Hecatomb.name) => spellbook(Hecatomb.name, "Doom Phase", "After placing all Tomb-Herd from Death March, but before resetting the counter to 0, you may spend residual Death's Head toward the cost of a Ritual of Annihilation as Power. If you only spent Death's Head toward the cost of a Ritual, do not advance the Ritual Marker.")
        case $("TS", GreenDecay.name) => spellbook(GreenDecay.name, "Gather Power Phase", "If Tombstalker Gla'aki is in play, captured Cultists gain you 1 Elder Sign (instead of 1 Power) during the Gather Power Phase.")
        case $("TS", Undulate.name) => spellbook(Undulate.name, "Ongoing", "Your Units may carry one of your Units of lesser cost when moving for free. This effect stacks.")


        // Firstborn (FB): faction info card showing unique ability (Writhe), units, and Crater building
        case $("FB") => faction(FB, "info:fb-background", Writhe, "Action: Cost 2",
            "Roll dice equal to your Power. For each Kill: Eliminate a Unit you control, any of your Acolytes Eliminated are instead replaced with Desiccated. For each Pain, relocate your Unit to any Area. Before applying these results, you may reroll ALL these dice once.<br/><br/><span class=ability-color>Crater</span> <span class=cost-color>(Building):</span> Any Gate (other than Yog-Sothoth) that coexists in an Area with a Crater is immediately destroyed.",
            $(Augury, Carnage, DevilsMark), $(
            (Acolyte,        6, "1", "0", s""""""),
            (Desiccated,     6, "2", "0+", s"""<div class=p>Spellbook: ${reference(FB, TheEyeOpens)}</div><div class=p>${combat} 1 if in a Land Area.</div>"""),
            (RevenantOfKnaa, 2, "3", "3", s"""<div class=p>Spellbooks: ${reference(FB, CyclopeanGaze)}, ${reference(FB, CallOfTheFaithful)}</div>"""),
            (Ghatanothoa,    1, calc(g => { implicit val gg : Game = g; math.max(1, 11 - g.ritualCost) }), calc(g => { implicit val gg : Game = g; FB.power }), s"""<div class=p>Spellbooks: ${reference(FB, CyclopeanGaze)}, ${reference(FB, CallOfTheFaithful)}</div><div class=p><span class=ability-color>How to Awaken Ghatanothoa, Devil-God</span></div><div class=p>1) Pay 11 Power minus the cost of a Ritual of Annihilation</div><div class=p>2) Ghatanothoa appears in your Start Area</div><div class=p>3) Flip all of your face-down spellbooks face-up</div><div class=p>${combat} Equal to your Power.</div><div class=p><span class=ability-color>Infernal Pact</span> (Ongoing) You may discount the cost of any Action you perform by flipping any number of your faceup faction spellbooks facedown, reducing that cost by 1 per faction spellbook flipped.</div>""")
        ), setup = true)

        // Firstborn (FB): setup overlay
        case $("FB", "Setup") => requirement("After Ancients but before Tcho-Tcho, place 6 Acolytes and a Controlled Gate in an empty Area. Start with 8 Power. You have no High Priest, but in games with High Priests you gain 1 extra Power during Gather Power.")

        // Firstborn (FB): spellbook requirement info card overlays
        case $("FB", FBNoAcolytesInStart.text) => requirement("None of your Acolytes are in your Start Area.")
        case $("FB", FBAwakenGhatanothoa.text) => requirement("Awaken Ghatanothoa.")
        case $("FB", FBTwoFacedownSpellbooks.text) => requirement("Have two facedown spellbooks.")
        case $("FB", FBSecondAwakening.text) => requirement("Awaken Ghatanothoa a second time.")
        case $("FB", FBMostDoomOrMoreGates.text) => requirement("Have more Doom than any other player OR Control more Gates than the First Player.")
        case $("FB", FBThirdAwakening.text) => requirement("Awaken Ghatanothoa a third time.")

        // Firstborn (FB): spellbook info card overlays
        case $("FB", Augury.name) => spellbook("Augury", "Ongoing", "Put a Kill on this spellbook for each Kill that was cancelled or unapplied in a Battle you were in. Whenever you roll a blank (for Battle or Writhe) you may replace it with a Kill from this Spellbook. If this spellbook is flipped, discard all dice on it.")
        case $("FB", Carnage.name) => spellbook("Carnage", "Post-Battle", "If you AND your opponent Killed or Eliminated Units in the Battle, you may pay 1 Power or flip any of your spellbooks facedown (including this one) to gain an Elder Sign.")
        case $("FB", TheEyeOpens.name) => spellbook("The Eye Opens", "Action: Cost 1", "For each Area containing a Desiccated and enemy Cultist(s): choose an Enemy Faction to Eliminate one of their Cultists in that Area then Eliminate your Desiccated in that Area to gain a Power.")
        case $("FB", CyclopeanGaze.name) => spellbook("Cyclopean Gaze", "Ongoing", "Whenever an opponent ends an Action in any Area(s) containing Revenant(s) and/or Ghatanothoa, they must Pain one of their Units from those Areas for each Revenant and/or Ghatanothoa present, with Firstborn choosing where the Units are Pained, following normal Pain rules.")
        case $("FB", DevilsMark.name) => spellbook("Devil's Mark", "Doom Phase", "Place a Crater in a LAND AREA with your Controlled Gate. Destroy all Gates you Control there &amp; gain an Elder Sign for each Gate destroyed. If the Crater was placed in an Area with a Faction Glyph (even your own) gain 1 Power for each Crater in play (including that one).")
        case $("FB", CallOfTheFaithful.name) => spellbook("Call of the Faithful", "Unlimited Action: Cost 0", "Place an Acolyte from your Pool in an Area with Ghatanothoa and/or a Revenant. You may not use this ability in an Area containing one of your Acolytes.")


        // Tcho-Tcho (TT): faction info card
        case $("TT") => faction(TT, "info:tt-background", Sycophancy, "Ongoing",
            "When an enemy player does a Ritual of Annihilation, either you gain 1 Doom, or he gains 1 fewer Doom, his choice.",
            $(), $(
            (Acolyte,       6, "1", "0",  s"""<div class=p>Spellbook: ${reference(TT, Soulless)}</div>"""),
            (HighPriest,    3, "3", "0",  s"""<div class=p><span class=ability-color>Unspeakable Oath</span> ${cost("(Ongoing):")} At the end of any player's Action (even if it is not your turn), Sacrifice your High Priest (return him to your Pool) and gain 2 Power. This may also be done during the Gather Power and Doom phase.</div><div class=p>Spellbooks: ${reference(TT, Martyrdom)}, ${reference(TT, Hierophants)}, ${reference(TT, TabletsOfTheGods)}</div>"""),
            (ProtoShoggoth, 6, "2", "1",  s"""<div class=p>Spellbook: ${reference(TT, TerrorSB)}</div>"""),
            (UbboSathla,    1, "6/0", calc(g => g.ubboGrowth),  s"""
                <div class=p>${cost("How to Awaken Ubbo-Sathla:")}</div>
                <div class=p>${cost("1)")} You must have a Controlled Gate and a High Priest in play (he need not be with the Gate) during the Doom Phase or the Action Phase.</div>
                <div class=p>${cost("2)")} If it is the Doom Phase, pay 0 Power; if it is the Action Phase, pay <span class=cost-color>6 Power</span>.</div>
                <div class=p>${cost("3)")} Eliminate the High Priest, then place Ubbo-Sathla at your Controlled Gate.</div>
                <div class=p>${combat} Equals the Growth counter value on the Doom track.</div>
                <div class=p><span class=ability-color>Hell's Banquet</span> ${cost("(Doom Phase):")} Once Ubbo-Sathla has been Awakened, each Doom Phase (whether or not Ubbo-Sathla is still in play), roll 1d6 and increase the Growth counter by the die roll.</div>""")
        ), "Faction Card Text reflects Tsang Tribe spellbooks regardless of which tribe was chosen, similar to real world faction card.", setup = true,
            sbLine = s"""Spellbooks: <span class=cost-color>Tsang:</span> ${reference(TT, Idolatry)}, ${reference(TT, Martyrdom)}, ${reference(TT, TabletsOfTheGods)} &nbsp; <span class=cost-color>Leng:</span> ${reference(TT, DarkRituals)}, ${reference(TT, Fulmination)}, ${reference(TT, SurpriseSB)} &nbsp; <span class=cost-color>Sarkomand:</span> ${reference(TT, Doomsday)}, ${reference(TT, Inerrant)}, ${reference(TT, OtherworldAlliances)}""")

        // Tcho-Tcho (TT): spellbook requirement info card overlays
        case $("TT", "Setup") => requirement("After all players set up except Opener and Windwalker: 8 Power, 6 Acolytes & a Controlled Gate in an empty Area containing a faction Glyph. Set Ubbo-Sathla's Growth counter to 0 on the Doom Track. In games with the High Priest expansion, one Acolyte is replaced with a High Priest.")

        case $("TT", TTSycophancyTrigger.text)    => requirement("Another faction performs a Ritual of Annihilation OR reaches 15 Doom.")
        case $("TT", TTEarnElderSign.text)         => requirement("Earn an Elder Sign.")
        case $("TT", TTThreeElderSigns.text)       => requirement("Own 3 or more Elder Signs.")
        case $("TT", TTRemoveControlledGate.text)  => requirement("Remove a Gate you control in your Start Area.")
        case $("TT", TTGOOKilledInBattle.text)     => requirement("Any GOO is Killed in Battle.")
        case $("TT", TTAwakenUbboSathla.text)      => requirement("Awaken Ubbo-Sathla.")

        // Tcho-Tcho (TT): faction ability and shared spellbook info overlays
        case $("TT", Sycophancy.name) => spellbook(Sycophancy.name, "Doom Phase (Faction Ability)", "When an enemy player does a Ritual of Annihilation, either you gain 1 Doom, or he gains 1 fewer Doom, his choice.")
        case $("TT", Hierophants.name) => spellbook(Hierophants.name, "Ongoing (All Tribes)", "When you earn a Faction Spellbook (including this one), place a High Priest at one of your Gates. If there are no High Priests in your Pool, instead advance Ubbo-Sathla's Growth counter by 1. When this Spellbook is first taken, if you are using the High Priests expansion, then all Factions place a High Priest at one of their Gates.")
        case $("TT", Soulless.name) => spellbook(Soulless.name, "Ongoing (All Tribes)", "When Captured and Sacrificed, your Cultists provide 0 Power (instead of the normal 1 Power).")
        case $("TT", TerrorSB.name) => spellbook(TerrorSB.name, "Battle (All Tribes)", "Choose one: Your enemy's Combat total is reduced by 1 per Proto-Shoggoth in the Battle. OR Your Combat total is increased by 1 per Proto-Shoggoth in the Battle.")

        // Tcho-Tcho (TT): Tsang exclusive spellbooks
        case $("TT", Idolatry.name) => spellbook(Idolatry.name, "Action: Cost 1 (Tsang Tribe)", "Select an Area containing another Faction's starting Glyph (even if that Faction is not in play). Move any or all of your Units in adjacent Areas into the selected Area.")
        case $("TT", Martyrdom.name) => spellbook(Martyrdom.name, "Post-Battle (Tsang Tribe)", "If your High Priest is Killed, all Kills assigned to your other Units become Pains instead.")
        case $("TT", TabletsOfTheGods.name) => spellbook(TabletsOfTheGods.name, "Doom Phase (Tsang Tribe)", "When you perform a Ritual of Annihilation, you also receive 1 additional Elder Sign for each Gate at which you have any High Priests. Then, Eliminate all your High Priests. This is not optional.")

        // Tcho-Tcho (TT): Leng exclusive spellbooks
        case $("TT", DarkRituals.name) => spellbook(DarkRituals.name, "Action: Cost 0 (Leng Tribe)", "Flip this spellbook face down. All Factions with your High Priest(s) in their Start Areas must pay you 2 Power or 2 Doom (their choice). A Faction with less than 2 Power or Doom is immune. Flip this Spellbook face up again at the Doom Phase.")
        case $("TT", Fulmination.name) => spellbook(Fulmination.name, "Post-Battle (Leng Tribe)", "If Ubbo-Sathla is Killed in a Battle, you may remove it from the game permanently, and gain 1 Elder Sign for each Unit Killed (by either side) in that Battle.")
        case $("TT", SurpriseSB.name) => spellbook(SurpriseSB.name, "Action: Cost 2 (Leng Tribe)", "Choose an enemy Faction. That player selects and Eliminates one of their Acolytes; Replace it with a Proto-Shoggoth from your Pool.")

        // Tcho-Tcho (TT): Sarkomand exclusive spellbooks
        case $("TT", Doomsday.name) => spellbook(Doomsday.name, "Once Only (Sarkomand Tribe)", "If you have a Controlled Gate, flip this card face down, then immediately take from the Pool one Independent Great Old One with a cost of exactly 2 or 4 and place it at that Gate. Take its Loyalty Card.")
        case $("TT", Inerrant.name) => spellbook(Inerrant.name, "Doom Phase (Sarkomand Tribe)", "When you perform a Ritual of Annihilation, gain 1 additional Elder Sign for each enemy-Controlled Gate at which you have any Great Old Ones.")
        case $("TT", OtherworldAlliances.name) => spellbook(OtherworldAlliances.name, "Ongoing (Sarkomand Tribe)", "Your Neutral Monsters and Terrors have +1 Combat.")

        // Tcho-Tcho (TT): tribe selection overlays — all 3 spellbooks in a single table via multiSpellbook
        case $("TT-TribeLeng") =>
            multiSpellbook("",
                (DarkRituals.name, "Action: Cost 0", "Flip this spellbook face down. All Factions with your High Priest(s) in their Start Areas must pay you 2 Power or 2 Doom (their choice). A Faction with less than 2 Power or Doom is immune. Flip this Spellbook face up again at the Doom Phase."),
                (Fulmination.name, "Post-Battle", "If Ubbo-Sathla is Killed in a Battle, you may remove it from the game permanently, and gain 1 Elder Sign for each Unit Killed (by either side) in that Battle."),
                (SurpriseSB.name, "Action: Cost 2", "Choose an enemy Faction. That player selects and Eliminates one of their Acolytes; Replace it with a Proto-Shoggoth from your Pool."))
        case $("TT-TribeSarkomand", hasIGOOs : Boolean) =>
            val warning = hasIGOOs.not.??("<tr><td></td><td><div style='color:#ff4444;font-weight:bold;text-transform:uppercase;padding:4px 0 8px 0;'>Warning — Doomsday will not function without 2/4 power iGOOs.</div></td><td></td></tr>")
            multiSpellbook(warning,
                (Doomsday.name, "Once Only", "If you have a Controlled Gate, flip this card face down, then immediately take from the Pool one Independent Great Old One with a cost of exactly 2 or 4 and place it at that Gate. Take its Loyalty Card."),
                (Inerrant.name, "Doom Phase", "When you perform a Ritual of Annihilation, gain 1 additional Elder Sign for each enemy-Controlled Gate at which you have any Great Old Ones."),
                (OtherworldAlliances.name, "Ongoing", "Your Neutral Monsters and Terrors have +1 Combat."))
        case $("TT-TribeSarkomand") =>
            multiSpellbook("",
                (Doomsday.name, "Once Only", "If you have a Controlled Gate, flip this card face down, then immediately take from the Pool one Independent Great Old One with a cost of exactly 2 or 4 and place it at that Gate. Take its Loyalty Card."),
                (Inerrant.name, "Doom Phase", "When you perform a Ritual of Annihilation, gain 1 additional Elder Sign for each enemy-Controlled Gate at which you have any Great Old Ones."),
                (OtherworldAlliances.name, "Ongoing", "Your Neutral Monsters and Terrors have +1 Combat."))
        case $("TT-TribeTsang") =>
            multiSpellbook("",
                (Idolatry.name, "Action: Cost 1", "Select an Area containing another Faction's starting Glyph (even if that Faction is not in play). Move any or all of your Units in adjacent Areas into the selected Area."),
                (Martyrdom.name, "Post-Battle", "If your High Priest is Killed, all Kills assigned to your other Units become Pains instead."),
                (TabletsOfTheGods.name, "Doom Phase", "When you perform a Ritual of Annihilation, you also receive 1 additional Elder Sign for each Gate at which you have any High Priests. Then, Eliminate all your High Priests. This is not optional."))


        // Bubastis (BB): faction info card (standard and alt-spellbooks variant)
        case $("BB")                     => bbFactionOverlay(false)
        case $("BB", altSB : Boolean)    => bbFactionOverlay(altSB)

        // Defilers Court (DC): faction info card — Homebrew faction
        // Unique abilities: Tenebrosum (Ongoing) + Depravity (Gather Power).
        // Card art transcribed from Defiler_Faction_Card.png + Defiler_Spellbooks.png.
        // Fix HB-77 (2026-06-06): Y'Golonac awaken cost is dynamic — reads the
        // current DC spellbook count from Overlays.currentGame. Pattern mirrors
        // TS Glaaki's awakenCost(): live formula, not a static "?".
        case $("DC") =>
            val ygCostDisplay : String = Overlays.currentGame match {
                case Some(g) => { implicit val gg : Game = g; s"${DC.spellbooks.num} Power" }
                case None    => "?"
            }
            faction(DC, "info:dc-background", Tenebrosum, "Ongoing",
            "When you perform a Common or Spellbook Action, you may perform the same Action again (if it is available to you) using Sin as if it were Power.<br/><br/>" +
            "<span class=ability-color>Depravity</span> <span class=cost-color>(Gather Power):</span> Gain 1 Sin for each Cultist you have on the map. Sin is not Power & can be kept over multiple phases with a max equal to twice the Ritual Marker.",
            $(), $(
            (Acolyte,         6, "1", "0", s"""<div class=p>Start on Spellbook requirement slots. Released into play upon SB acquisition.</div><div class=p>Spellbook: ${reference(DC, Proselytize)}</div>"""),
            (MindlessHusk,    5, "1", "1", s"""<div class=p>Spellbook: ${reference(DC, Eschar)}</div>"""),
            (FallenProphet,   4, "3", "?", s"""<div class=p>Combat: During your turn, equals the number of enemy Cultists in the Area. Any other time, equals the number of your Cultists in the Area.</div><div class=p>Spellbook: ${reference(DC, Pilgrimage)}</div>"""),
            (YgolonacDC,      1, ygCostDisplay, calc(g => (g.dcSin + 1) / 2), s"""
                <div class=p>Spellbooks: ${reference(DC, Lure)}, ${reference(DC, Satiate)}, ${reference(DC, DarkBargain)}</div>
                <div class=p>${cost(s"How to Awaken ${YgolonacDC.name}:")}</div>
                <div class=p>${cost("1)")} Pay Power equal to the number of Spellbooks on your Faction Sheet.</div>
                <div class=p>${cost("2)")} Y'Golonac appears in a LAND AREA lacking a Controlled Gate.</div>
                <div class=p>${combat} Equals half your amount of Sin (rounded up).</div>
                <div class=p><span class=ability-color>Bacchanal</span> ${cost("(Ongoing)")} Y'Golonac can Build & Control Gates, & generates 1 Power and 1 Sin in the Gather Power Phase.</div>""")
        ), setup = true)

        // Defilers Court (DC): setup overlay
        case $("DC", "Setup") => requirement("Start with 4 Power, 0 Sin, and no Units on the map. Your Start Area is the first Area you Awaken Y'Golonac. Put your 6 Acolytes on each of your Spellbook requirements (they are not initially in your Unit Pool). When you gain a Spellbook, place that Acolyte into any Area. Once in play, your Acolytes function (and die) as normal. Any Serpent Men placed on your Faction Sheet (via Ancient Sorcery) remain for the entire game, and Sleeper will need to place 2 to copy each of your abilities.")

        // Defilers Court (DC): spellbook requirement info card overlays
        case $("DC", ProselytizeReq.text) => requirement("You may take this spellbook in the Doom Phase. When you do, gain 2 Sin per enemy Great Old One in play.")
        case $("DC", SatiateReq.text)     => requirement("You may take this spellbook in the Doom Phase. When you do, gain 1 Power for each Spellbook already on your Faction Sheet and 1 Sin for each Spellbook remaining in your Pool other than the one you are now taking. (Power + Sin always totals 5.)")
        case $("DC", LureReq.text)        => requirement("Have no Mindless Husks in your Pool.")
        case $("DC", EscharReq.text)      => requirement("Have no Fallen Prophets in your Pool.")
        case $("DC", PilgrimageReq.text)  => requirement("Any player performs a Ritual of Annihilation.")
        case $("DC", DarkBargainReq.text) => requirement("Awaken Y&#39;Golonac, Lord of Sin.")

        // Defilers Court (DC): spellbook info card overlays (verbatim from card art)
        case $("DC", Tenebrosum.name)  => spellbook(Tenebrosum.name,  "Ongoing (Faction Ability)", "When you perform a Common or Spellbook Action, you may perform the same Action again (if it is available to you) using Sin as if it were Power.")
        case $("DC", Depravity.name)   => spellbook(Depravity.name,   "Gather Power (Faction Ability)", "Gain 1 Sin for each Cultist you have on the map. Sin is not Power & can be kept over multiple phases with a max equal to twice the Ritual Marker.")
        case $("DC", Proselytize.name) => spellbook(Proselytize.name, "Ongoing", "Each of your Acolytes 'drag' an enemy Acolyte of each enemy Faction (of those player(s) choice) from any Areas they move from, to the Area they move to.")
        case $("DC", Satiate.name)     => spellbook(Satiate.name,     "Action: Cost 2", "Capture a Cultist from each Faction with Cultists in Y'Golonac's Area including yourself. Gain 1 Elder Sign for each Cultist captured beyond the first. This Capture cannot be protected by the presence of enemy Great Old Ones or any other abilities (like Lunacy's capture protection, or Masquerade).")
        case $("DC", Lure.name)        => spellbook(Lure.name,        "Action: Cost 1", "Each enemy Faction must move one of their Cultists from a (non-Moon) Area adjacent to Y'Golonac, into Y'Golonac's Area. Enemy Cultists in Areas containing an enemy Great Old One, Terror or Faction Buildings are exempt.")
        case $("DC", Eschar.name)      => spellbook(Eschar.name,      "Post-Battle", "Gain 1 Sin per Mindless Husk that is Killed in Battle.")
        case $("DC", Pilgrimage.name)  => spellbook(Pilgrimage.name,  "Action: Cost 1", "Choose a Fallen Prophet, then move any or all of your other Units from that Area to an adjacent Area for free.")
        case $("DC", DarkBargain.name) => spellbook(DarkBargain.name, "Action: Cost 0", "If Y'Golonac is in play, all enemies have 30 seconds to choose a number using a D6. You gain Sin equal to one of those numbers of your choice, then distribute an equal amount of Power as evenly as possible among all enemies. Flip this spellbook facedown until the Gather Power Phase.")

        // ── COLOUR OUT OF SPACE (CS) — Homebrew faction overlays ──────────────
        // Delegated to csOverlay(...) to keep the giant `info` match under the JVM
        // 64KB method-size limit.
        case s2 if s2.headOption.exists(_ == "CS") => csOverlay(s2)

        // ── THE INVASION (TI) — Homebrew faction overlays ─────────────────────
        // Delegated to tiOverlay(...) to keep the giant `info` match under the JVM
        // 64KB method-size limit.
        case s2 if s2.headOption.exists(_ == "TI") => tiOverlay(s2)

        // ── FACELESS BLIGHT (FBE) — Homebrew faction overlays ───────────────
        // Delegated to fbeOverlay(...) to keep the giant `info` match under the JVM
        // 64KB method-size limit (the inline cases overflowed it).
        case s2 if s2.headOption.exists(_ == "FBE") => fbeOverlay(s2)

        // ── PERMEATION (PRM) — Homebrew faction overlays ─────────────────────
        case s2 if s2.headOption.exists(_ == "PRM") => prmOverlay(s2)

        // ── SPHINX WORSHIPPERS (SW) — Homebrew designer faction overlays ─────
        // Delegated to swOverlay(...) to keep the giant `info` match under the
        // JVM 64KB method-size limit (same idiom as CS/TI/FBE/PRM above).
        case s2 if s2.headOption.exists(_ == "SW") => swOverlay(s2)

        // ── TRIBULATION v16 (TRB) — Homebrew designer faction overlays ───────
        // Delegated to trbOverlay(...) to keep the giant `info` match under the
        // JVM 64KB method-size limit (same idiom as CS/TI/FBE/PRM/SW above).
        // NOT the same faction as DGT (handled earlier in the info() chain by
        // infoDGT) — see FactionTRB.scala header note for the full disambiguation.
        case s2 if s2.headOption.exists(_ == "TRB") => trbOverlay(s2)

        // NOTE: Tribulation (DGT) overlays are handled earlier in the info() chain
        // by infoDGT (defined above, before infoMain is ever reached), which is the
        // live, current copy. A second, stale "DGT" dispatch (dgtOverlay/
        // dgtFactionOverlay, with wording that no longer matches the design) used to
        // live here as dead code — removed 2026-10-14 per Faction Build Manual Task
        // 1.11 ("if the faction card is defined in more than one info... function,
        // the first one wins" — this exact DGT duplicate was the manual's example).

        // Bubastis (BB): alternate spellbooks info overlay.
        // Help text shows the FULL rulebook text of both replacement spellbooks
        // (Syzygy and Carnivore), mirroring the DS Alternate Spellbooks help
        // pattern at line ~534. Verbatim wording matches the spellbook overlays
        // at lines 897-898 below.
        case $("BBAlternateSpellbooks") => spellbook("Bubastis — Alternate Spellbooks", "",
            s"<span class=ability-color>${Catabolism.name}</span> is replaced with <span class=ability-color>${Syzygy.name}</span>, and <span class=ability-color>${Ailurophobia.name}</span> is replaced with <span class=ability-color>${Carnivore.name}</span>:<br/><br/>" +
            s"<span class=ability-color>${Syzygy.name}</span> <span class=cost-color>(Doom Phase)</span><br/>" +
            "If you have no units on the Moon, gain an Elder Sign.<br/><br/>" +
            s"<span class=ability-color>${Carnivore.name}</span> <span class=cost-color>(Post-Battle)</span><br/>" +
            "Gain 1 Doom per enemy Monster Killed or Eliminated by You in Battle.")

        // (bbFactionOverlay is defined as a helper method near the bottom of this file)

        // Bubastis (BB): spellbook requirement info card overlays
        case $("BB", Pay2ForBB.text)            => requirement("As your Action, pay 2 Power.")
        case $("BB", NoEarthCatsOnMoon.text)    => requirement("None of your Earth Cats are on the Moon.")
        case $("BB", CatInEveryEnemyStart.text) => requirement("A Cat is in every enemy Faction's Start Area; gain 1 Power per enemy Faction.")
        case $("BB", MarsOrSaturnLost.text)     => requirement("A Cat from Mars or Saturn is Killed or Eliminated.")
        case $("BB", UranusLost.text)           => requirement("A Cat from Uranus is Killed or Eliminated.")
        case $("BB", AwakenBastet.text)         => requirement("Awaken Bastet.")

        // Bubastis (BB): spellbook info card overlays
        case $("BB", Catabolism.name)   => spellbook(Catabolism.name,   "Ongoing",         "Earth Cats can Recruit monsters, as if the monsters were cultists, instead of needing to Summon them.")
        case $("BB", Zagazig.name)      => spellbook(Zagazig.name,      "Pre-Battle",      "If a Cat from Mars is in the Battle, all rolled Pains become Kills, and all rolled Kills become Pains.")
        case $("BB", Savagery.name)     => spellbook(Savagery.name,     "Pre-Battle",      "Pay 1 Power to increase the Combat of all Cats from Saturn by 4 for this Battle.")
        case $("BB", Predator.name)     => spellbook(Predator.name,     "Post-Battle",     "If a Cat from Uranus was in the Battle, you can select one Unit lost by the enemy. He must eliminate a second Unit of that type anywhere on the Map, if possible.")
        case $("BB", Catnapping.name)   => spellbook(Catnapping.name,   "Action: Cost 1",  "Choose any or all enemy Factions in Bastet’s Area. Move all Units belonging to those Faction(s) from that Area to the Moon. When an enemy Unit on the Moon leaves, you gain the Power they spend on movement.")
        case $("BB", Ailurophobia.name) => spellbook(Ailurophobia.name, "Doom Phase",      "Gain 1 Doom per Monster Cat Variety sharing any non-Moon Area with Unit(s) from enemy Factions.")

        // Bubastis (BB): alternate spellbook info card overlays
        case $("BB", Syzygy.name)    => spellbook(Syzygy.name,    "Doom Phase",  "If you have no units on the Moon, gain an Elder Sign.")
        case $("BB", Carnivore.name) => spellbook(Carnivore.name, "Post-Battle", "Gain 1 Doom per enemy Monster Killed or Eliminated by You in Battle.")

        // Bubastis (BB): Requires Attention info card (Bastet's per-GOO doom-phase ritual)
        case $("BB", RequiresAttention.name) => spellbook(RequiresAttention.name, "Doom Phase", "If Bastet is in an Area containing an enemy Cultist, you may perform a Ritual of Annihilation. For you, this adds exactly 4 Doom plus: if Bastet's Area has an Enemy-Controlled Gate, gain 1 Elder Sign; if Bastet's Area has an Enemy Great Old One, gain 2 Elder Sign. These rewards are additive.")

        // Bubastis (BB): Moon overlay — clicking the small Moon HUD button in the
        // top-right of the map opens this LARGE-Moon view. The big Moon image
        // auto-fits inside the map area (the overlay container is the map pane,
        // sized 60vw × 60vh per index.html). The Moon disc must fit top-to-bottom
        // INSIDE that pane, NOT spill out and NOT exceed the viewport.
        //
        // Background MUST be transparent — only the round Moon PNG should show
        // through, floating against whatever is behind the overlay. No black
        // square, no dark wash, no opaque table backdrop.
        //
        // Each unit currently on the Moon is rendered as the SAME map sprite
        // image used elsewhere on the board (NOT a text list, NOT a silhouette).
        // Sprites are SCATTERED across the moon disc — placed at varied (x, y)
        // positions in a polar layout (rings of increasing radius) so the result
        // looks like a region with units strewn across it, not a straight line
        // or flex-wrapped grid. This is the closest HTML analog to drawMap's
        // findAnother random-placement behavior for normal regions; we cannot
        // re-use the canvas bitmap engine here because the overlay is HTML, but
        // the visual outcome (scattered sprites inside the region) matches.
        //
        // Click anywhere on the overlay (handled by InfoOverlay's parent
        // click-to-hide) to dismiss back to the small Moon HUD.
        //
        // Filter: only units whose region == BB.moon are passed in (see
        // CthulhuWarsSolo.scala moonFigs = factions./~(ff => ff.at(BB.moon))).
        // This overlay does NOT iterate all BB units or all cat varieties —
        // it shows exactly the units who currently live in the Moon region,
        // exactly like rendering any other region.
        //
        // Encoding: unitList is a `;`-separated list of `assetId|displayName`
        // entries, packed in CthulhuWarsSolo.scala (see moonSpriteAssetId helper).
        case $("BB", "Moon", count : Int, unitList : String) =>
            bbMoonOverlay(count, unitList)

        case $("BB", "Moon") =>
            val moonSrc = imageSource("bb-moon-high-res")
            s"""<table style="background: transparent; width: 100%; height: 100%; border-collapse: collapse;">
              <tbody>
                <tr>
                  <td style="text-align: center; vertical-align: middle; padding: 0; background: transparent;">
                    <div style="position: relative; display: inline-block; max-width: 100%; max-height: 100%;">
                      <img src="$moonSrc" style="display: block; max-width: 100%; max-height: 60vh; width: auto; height: auto; background: transparent;" />
                    </div>
                  </td>
                </tr>
              </tbody>
            </table>"""

        // The Burrowers Beneath (TB): Mantle overlay — shows units on the Mantle.
        // Mirrors the BB Moon overlay pattern.
        case $("TB", "Mantle", count : Int, unitList : String, adjAreas : String) =>
            tbMantleOverlay(count, unitList, adjAreas)

        case $("TB", "Mantle") =>
            val mantleSrc = imageSource("tb-mantle")
            s"""<table style="background: transparent; width: 100%; height: 100%; border-collapse: collapse;">
              <tbody>
                <tr>
                  <td style="text-align: center; vertical-align: middle; padding: 0; background: transparent;">
                    <div style="position: relative; display: inline-block; max-width: 100%; max-height: 100%;">
                      <img src="$mantleSrc" style="display: block; max-width: 100%; max-height: 60vh; width: auto; height: auto; background: transparent;" />
                    </div>
                  </td>
                </tr>
              </tbody>
            </table>"""

        // Tombstalker (TS): Cursed Tomes overlay for TS's own card — shows all 11 tomes (white=remaining, grey=given away)
        case $("cursed-tomes", fStyle) if fStyle.toString == "ts" =>
            val givenAway = TSCursedTomesOverlay.tomesOnCard
            val allTomes = TSCursedTomesOverlay.factionTomes
            // Show all 11 tomes in ascending order — white if still on card, grey if given away
            val onCardRows = (1 to 11)./ { n =>
                val text = "Vol. " + tomeNumToRoman(n) + " \u2014 " + TSCursedTomesOverlay.tomeTexts.getOrElse(n, "")
                val opacity = if (n <= givenAway) "0.55" else "1"
                s"""<tr><td style="color:#c8c8c8;opacity:$opacity;padding:3px 12px;font-size:90%;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">$text</td></tr>"""
            }.mkString("")
            // Show tomes held by other factions
            val factionRows = allTomes.toList.flatMap { case (fs, tomes) =>
                tomes.sortBy(_._1)./ { case (n, faceDown) =>
                    val text = "Vol. " + tomeNumToRoman(n) + " \u2014 " + TSCursedTomesOverlay.tomeTexts.getOrElse(n, "")
                    val opacity = if (faceDown) "0.55" else "1"
                    s"""<tr><td style="color:#c8c8c8;opacity:$opacity;padding:3px 12px;font-size:90%;text-shadow:1px 1px 2px rgba(0,0,0,0.85);"><span class="$fs">[$fs]</span> $text</td></tr>"""
                }
            }.mkString("")
            val anyNonTsHolder = allTomes.exists { case (fs, t) => fs != "ts" && t.nonEmpty }
            val footer = if (anyNonTsHolder) TSCursedTomesOverlay.tomeFactionPowerBlock else ""
            s"""<table class="spellbook-table"><tbody><tr><td style="color:white;padding:4px 12px;font-weight:bold;border-bottom:1px solid grey;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">Cursed Tomes</td></tr>$onCardRows$factionRows$footer</tbody></table>"""

        // Tombstalker (TS): Cursed Tomes overlay for other factions — shows tomes held (white=face-up, grey=face-down)
        case $("cursed-tomes", fStyle) =>
            val tomes = TSCursedTomesOverlay.factionTomes.getOrElse(fStyle.toString, Nil)
            if (tomes.isEmpty) ""
            else {
                val rows = tomes.sortBy(_._1)./ { case (n, faceDown) =>
                    val text = "Vol. " + tomeNumToRoman(n) + " \u2014 " + TSCursedTomesOverlay.tomeTexts.getOrElse(n, "")
                    val opacity = if (faceDown) "0.55" else "1"
                    s"""<tr><td style="color:#c8c8c8;opacity:$opacity;padding:3px 12px;font-size:90%;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">$text</td></tr>"""
                }.mkString("")
                s"""<table class="spellbook-table"><tbody><tr><td style="color:white;padding:4px 12px;font-weight:bold;border-bottom:1px solid grey;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">Cursed Tomes</td></tr>$rows${TSCursedTomesOverlay.tomeFactionPowerBlock}</tbody></table>"""
            }

        case $("RoA") =>
            roaOverlay()

        case s if s.headOption.exists(h => h == "XSS" || h == "TB") => xssTbOverlay(s)


        case _ =>
            // println("onExternalClick " + s.mkString(" | "))
            ""
    }).but("")




    def tbMantleOverlay(count : Int, unitList : String, adjAreas : String) : String = {
            val mantleSrc = imageSource("tb-mantle")
            val rawEntries = if (unitList.toString.trim.nonEmpty)
                unitList.toString.split(";").toList
            else List.empty
            val parsed = rawEntries./(entry => {
                val parts = entry.split("\\|", 3)
                val assetId = if (parts.length > 0) parts(0).trim else ""
                val display = if (parts.length > 1) parts(1).trim else assetId
                val onMapH  = if (parts.length > 2)
                    scala.util.Try(parts(2).trim.toDouble).getOrElse(60.0)
                else 60.0
                val src     = if (assetId.nonEmpty)
                    hrf.web.getElem(assetId).as[dom.html.Image]./(_.src).|("")
                else ""
                (assetId, src, display, onMapH)
            }).filter { case (_, src, _, _) => src.nonEmpty }
            val spriteScale = 10.0 / 70.0
            def spriteHFor(onMapH : Double) : Double = (onMapH * spriteScale).min(12.0)
            val gateEntries = parsed.filter(_._1 == "gate")
            val unitEntries = parsed.filter(_._1 != "gate")
            val gateControlled = gateEntries.exists(_._3.contains("controlled"))
            val gateControllerEntries = if (gateEntries.nonEmpty && gateControlled) unitEntries.filter(e => e._3.contains("Cadavolyte") || e._3.contains("Acolyte")) else $[(String, String, String, Double)]()
            val abandonedCultistEntries = $[(String, String, String, Double)]()
            val otherUnits = if (gateEntries.nonEmpty && gateControlled) unitEntries.filter(e => !e._3.contains("Cadavolyte") && !e._3.contains("Acolyte")) else unitEntries
            val gateFigure = gateEntries.headOption./({ case (_, src, display, onMapH) =>
                val spriteH = spriteHFor(onMapH)
                f"""<img src="$src"
                         title="$display"
                         style="position: absolute; left: 50.00%%; top: 50.00%%; transform: translate(-50%%, -50%%); height: $spriteH%2.1f%%; width: auto; pointer-events: none; filter: drop-shadow(0 0 0.4em rgba(0,0,0,0.95));" />"""
            }).|("")
            val controllerFigure = gateControllerEntries.headOption./({ case (_, src, display, onMapH) =>
                val spriteH = spriteHFor(onMapH)
                f"""<img src="$src"
                         title="$display"
                         style="position: absolute; left: 50.00%%; top: 45.00%%; transform: translate(-50%%, -50%%); height: $spriteH%2.1f%%; width: auto; pointer-events: none; filter: drop-shadow(0 0 0.4em rgba(0,0,0,0.95)); z-index: 1;" />"""
            }).|("")
            val abandonedCultistFigures = abandonedCultistEntries./({ case (_, src, display, onMapH) =>
                val spriteH = spriteHFor(onMapH)
                f"""<img src="$src"
                         title="$display"
                         style="position: absolute; left: 25.00%%; top: 50.00%%; transform: translate(-50%%, -50%%); height: $spriteH%2.1f%%; width: auto; pointer-events: none; filter: drop-shadow(0 0 0.4em rgba(0,0,0,0.95));" />"""
            }).mkString("")
            val remainingControllers = if (gateControllerEntries.nonEmpty) gateControllerEntries.drop(1) else $[( String, String, String, Double)]()
            val allOther = (remainingControllers ++ otherUnits).toList
            val n = allOther.length
            val positions : List[(Double, Double)] = if (n == 0) Nil else {
                val step = 360.0 / n
                (0 until n).toList./(i => {
                    val angle = (i * step - 90.0) * math.Pi / 180.0
                    val radius = if (n <= 3) 25.0 else 30.0
                    (50.0 + radius * math.cos(angle), 50.0 + radius * math.sin(angle))
                })
            }
            val otherFigures = allOther.zip(positions)./({ case ((_, src, display, onMapH), (xPct, yPct)) =>
                val spriteH = spriteHFor(onMapH)
                f"""<img src="$src"
                         title="$display"
                         style="position: absolute; left: $xPct%2.2f%%; top: $yPct%2.2f%%; transform: translate(-50%%, -50%%); height: $spriteH%2.1f%%; width: auto; pointer-events: none; filter: drop-shadow(0 0 0.4em rgba(0,0,0,0.95));" />"""
            }).mkString("")
            val figureLayer = if (count > 0)
                s"""<div style="position: absolute; top: 0; left: 0; width: 100%; height: 100%; pointer-events: none; overflow: hidden;">$gateFigure$controllerFigure$abandonedCultistFigures$otherFigures</div>"""
            else ""
            val emptyCaption = if (count == 0)
                s"""<div style="position: absolute; bottom: 6%; left: 0; right: 0; text-align: center; color: white; text-shadow: 0 0 4px black, 0 0 4px black; font-size: 0.35em;">The Mantle is empty.</div>"""
            else ""
            val adjCaption = if (adjAreas.toString.trim.nonEmpty)
                s"""<div style="position: absolute; top: 4%; left: 0; right: 0; text-align: center; color: white; text-shadow: 0 0 4px black, 0 0 4px black; font-size: 0.275em;">to: ${adjAreas.toString.trim}</div>"""
            else ""
            s"""<table style="background: transparent; width: 100%; height: 100%; border-collapse: collapse;">
              <tbody>
                <tr>
                  <td style="text-align: center; vertical-align: middle; padding: 0; background: transparent;">
                    <div style="position: relative; display: inline-block; max-width: 100%; max-height: 100%;">
                      <img src="$mantleSrc" style="display: block; max-width: 100%; max-height: 60vh; width: auto; height: auto; background: transparent;" />
                      $figureLayer
                      $emptyCaption
                      $adjCaption
                    </div>
                  </td>
                </tr>
              </tbody>
            </table>"""
    }

    def bbMoonOverlay(count : Int, unitList : String) : String = {
            val moonSrc = imageSource("bb-moon-high-res")
            val rawEntries = if (unitList.toString.trim.nonEmpty)
                unitList.toString.split(";").toList
            else List.empty
            // Each entry: "asset-id|Display Name (FAC)|onMapH". Render the map
            // sprite image. Defensive empty fallback on missing asset ids so the
            // overlay never breaks if a future unit class slips through without a
            // sprite mapping. The 3rd field (BB Moon sizing): the unit's on-map
            // sprite height in map-pixel space. Defaults to 70 (Earth Cat height)
            // for legacy 2-field entries so old cached payloads still render.
            val parsed = rawEntries./(entry => {
                val parts = entry.split("\\|", 5)
                val assetId = if (parts.length > 0) parts(0).trim else ""
                val display = if (parts.length > 1) parts(1).trim else assetId
                val hp      = if (parts.length > 2) parts(2).trim else "alive"
                val onMapH  = if (parts.length > 3)
                    scala.util.Try(parts(3).trim.toDouble).getOrElse(70.0)
                else 70.0
                val fShort  = if (parts.length > 4) parts(4).trim else ""
                val src     = if (assetId.nonEmpty) {
                    val tint = fShort match {
                        case "GC" => CthulhuWarsSolo.Processing(|("#77a055"), |("#222222"), None)
                        case "CC" => CthulhuWarsSolo.Processing(|("#4977b3"), |("#111111"), None)
                        case "BG" => CthulhuWarsSolo.Processing(|("#cd3233"), None, |("#555555"))
                        case "YS" => CthulhuWarsSolo.Processing(|("#ffd000"), |("#663344"), None)
                        case "WW" => CthulhuWarsSolo.Processing(|("#88a9be"), |("#5577aa"), None)
                        case "SL" => CthulhuWarsSolo.Processing(|("#db6a33"), |("#4a1a1a"), None)
                        case "OW" => CthulhuWarsSolo.Processing(|("#6c4296"), None, |("#4c4c4c"))
                        case "AN" => CthulhuWarsSolo.Processing(|("#47a5bc"), |("#333333"), None)
                        case "TS" => CthulhuWarsSolo.Processing(|("#BDE0BC"), |("#333333"), None)
                        case "FB" => CthulhuWarsSolo.Processing(|("#CB307E"), |("#333333"), None)
                        case "DS" => CthulhuWarsSolo.Processing(|("#3A2825"), None, |("#120E0C"))
                        case "TT" => CthulhuWarsSolo.Processing(|("#fc9ca0"), |("#333333"), None)
                        case "BB" => CthulhuWarsSolo.Processing(|("#c8a84b"), |("#333333"), None)
                        case "DC" => CthulhuWarsSolo.Processing(|("#F0EDA8"), |("#333333"), None)
                        case "XSS" => CthulhuWarsSolo.Processing(|("#4a6b7a"), |("#333333"), None)
                        case "TB" => CthulhuWarsSolo.Processing(|("#8b6914"), |("#333333"), None)
                        case "CS" => CthulhuWarsSolo.Processing(|("#6b4c9a"), |("#333333"), None)
                        case "TI" => CthulhuWarsSolo.Processing(|("#94382b"), |("#333333"), None)
                        case "FBE" => CthulhuWarsSolo.Processing(None, None, None, |("#3d5f1c"))
                        case _    => CthulhuWarsSolo.Processing(None, None, None)
                    }
                    CthulhuWarsSolo.getTintedAsset(assetId, tint).toDataURL("image/png")
                } else ""
                (src, display, hp, onMapH)
            }).filter { case (src, _, _, _) => src.nonEmpty }
            // Fix 58 (propagated to HB 2026-07-23): use the dedicated Moon
            // placement bitmap (bb-moon-place / bb-moon-h-place, both now
            // pixel-1:1 with the moon image at 1024×878) to scatter sprites
            // strictly inside the moon disc. MoonPlacement.scatter returns RAW
            // PIXEL coordinates on that bitmap; we convert them to CSS % of the
            // moon image's dimensions once here — the same model the standard
            // map uses, with no normalize-then-stretch detour.
            val n = parsed.length
            // Moon sizing (OWNER-MANDATED, DO NOT FLATTEN): sprites scale
            // PROPORTIONAL to their real on-map height, anchored on the Earth Cat,
            // so the Moon matches the board — smallest (Earth Cat) to largest
            // (Bastet), exactly as the physical figures scale.
            //   EarthCat 70→14%  Mars 105→21%  Saturn 140→28%  Uranus 175→35%  Bastet 210→42%.
            // The owner has explicitly approved Bastet at 42% of the moon height as
            // the acceptable maximum, so we CAP at 42% — any unit at least as tall
            // as a Bastet (e.g. a visiting GOO) renders at 42% and never spills off
            // the disc, while everything smaller scales down proportionally. This
            // both preserves the cat→Bastet range AND prevents the mobile overflow.
            //
            // DO NOT revert this to a flat per-unit size ("= 14.0" / "match BB").
            // That regression has been re-introduced repeatedly (d3e8a76, ad2ec5b)
            // and is WRONG: the owner wants the size range, not uniform sprites.
            val moonSpriteScale = 14.0 / 70.0
            def baseSpriteHFor(onMapH : Double) : Double = (onMapH * moonSpriteScale).min(42.0)

            // ANTI-OVERLAP AUTO-SHRINK (BBMoonSizing): when many units crowd the
            // Moon their sprites overlap. Sum every sprite's box area (as a
            // fraction of the visible disc) at default size; if the total exceeds
            // the safe ratio (SAFE_AREA_RATIO = 0.60 — the value in live use — above which some unit is likely
            // >50% covered), shrink EVERY sprite by one uniform factor so the sum
            // lands right at the safe ratio. aspect(w/h) per unit comes from the
            // BB unit's on-map height (each BB unit class has a distinct onMapH:
            // EarthCat 70, Mars 105, Saturn 140, Uranus 175, Bastet 210); any
            // other faction's visiting unit uses the conservative default aspect.
            def moonUnitClass(onMapH : Double) : UnitClass = onMapH.round.toInt match {
                case 70  => EarthCat
                case 105 => CatFromMars
                case 140 => CatFromSaturn
                case 175 => CatFromUranus
                case 210 => Bastet
                case _   => EarthCat   // aspect default handled below for non-matches
            }
            val sumAreaRatio = parsed.map { case (_, _, _, onMapH) =>
                val hFrac = baseSpriteHFor(onMapH) / 100.0
                BBMoonSizing.areaFraction(moonUnitClass(onMapH), hFrac)
            }.sum
            val moonShrink = BBMoonSizing.shrinkFactor(sumAreaRatio)
            def spriteHFor(onMapH : Double) : Double = baseSpriteHFor(onMapH) * moonShrink
            val useHorizontal = dom.window.innerWidth > dom.window.innerHeight
            val seed = parsed.length * 31 + parsed./({ case (s, _, _, _) => s }).mkString.hashCode
            val moonW = MoonPlacement.moonImageW.toDouble
            val moonH = MoonPlacement.moonImageH.toDouble
            // Size-aware placement: feed each unit's sprite box height (image px,
            // after the anti-overlap shrink) and its width/height aspect so the
            // scatter can avoid overlaps by SIZE, not just centre distance, and
            // relax any residual overlap into the disc's empty space.
            val moonHeightsPx : Array[Double] = parsed.map { case (_, _, _, onMapH) =>
                spriteHFor(onMapH) / 100.0 * moonH
            }.toArray
            val moonAspects : Array[Double] = parsed.map { case (_, _, _, onMapH) =>
                BBMoonSizing.aspect(moonUnitClass(onMapH))
            }.toArray
            val rawScatter = MoonPlacement.scatterSized(useHorizontal, seed, moonHeightsPx, moonAspects)
            // Convert pixel coords on the placement bitmap (1:1 with the
            // displayed moon image) into CSS % of the moon image's dimensions.
            val positions : List[(Double, Double)] = rawScatter.toList./ { case (px, py) =>
                (px / moonW * 100.0, py / moonH * 100.0)
            }
            // The scatter only guarantees the sprite's CENTRE POINT lands on the
            // disc. Each sprite is then drawn centred on that point (translate
            // -50%,-50%), so a TALL unit whose centre sits near the rim still
            // hangs off the edge — a Cat from Uranus at 35% of the moon height
            // centred near the rim overhung the disc by ~26% of the radius.
            // That is the owner's original "spilling off the moon" complaint and
            // it survived the sizing fix, because it is a POSITION bug, not a
            // size bug. Pull each centre straight back toward the disc centre
            // until the whole sprite box fits inside the visible disc. Sizing is
            // deliberately NOT touched here — the proportional cat→Bastet range
            // is owner-mandated (see spriteHFor above); only the centre moves.
            // Kept identical to BB.
            def clampToDisc(xPct : Double, yPct : Double, spriteHPct : Double) : (Double, Double) = {
                // Visible disc on bb-moon-high-res.webp, MEASURED off the asset
                // (opaque-pixel bounding box on the 1024x878 image, 2026-07-27):
                // bbox x 134..892, y 60..820 -> centre (513, 440), radius 379.
                // An earlier draft of this used radius 391, which is 12px larger
                // than the disc really is and would have let tall sprites still
                // overhang the rim slightly. Use the measured figure.
                val dcx = 513.0; val dcy = 440.0; val dr = 379.0
                val xPx = xPct / 100.0 * moonW
                val yPx = yPct / 100.0 * moonH
                // Sprite box half-height in image px. Width is auto; these figures
                // are never much wider than tall, so a 1.15 factor covers the
                // corner reach without shoving small sprites needlessly inward.
                val halfH = spriteHPct / 100.0 * moonH / 2.0
                val inset = halfH * 1.15
                val maxR  = Math.max(dr - inset, 0.0)
                val dx = xPx - dcx
                val dy = yPx - dcy
                val dist = Math.sqrt(dx * dx + dy * dy)
                if (dist <= maxR || dist == 0.0) (xPct, yPct)
                else {
                    val k = maxR / dist
                    ((dcx + dx * k) / moonW * 100.0, (dcy + dy * k) / moonH * 100.0)
                }
            }
            // Each sprite's height is sized in ABSOLUTE PIXELS via a CSS variable
            // (--moon-h) that the moon <img> writes on load/resize (see onload
            // handler below). We deliberately do NOT use height: N% here: on mobile
            // Chrome/Safari a %-height whose ancestor has no definite height
            // resolves to `auto`, so the sprite fell back to the image's intrinsic
            // (huge) pixel size — the "enormous on mobile" bug. calc(var(--moon-h)
            // * fraction) is a definite length on every engine and cannot collapse.
            // Fallback 60vh only applies if the var is somehow unset.
            val unitFigures = parsed.zip(positions)./({ case ((src, display, hp, onMapH), (rawXPct, rawYPct)) =>
                val spriteHPct = spriteHFor(onMapH)
                val frac = spriteHPct / 100.0            // fraction of the moon height
                // Keep the whole sprite inside the disc (see clampToDisc above).
                val (xPct, yPct) = clampToDisc(rawXPct, rawYPct, spriteHPct)
                val hpOverlay = hp match {
                    case "killed" => s"""<img src="${imageSource("kill")}" style="position: absolute; top: 0; left: 0; width: 100%; height: 100%; pointer-events: none;" />"""
                    case "pained" => s"""<img src="${imageSource("pain")}" style="position: absolute; top: 0; left: 0; width: 100%; height: 100%; pointer-events: none;" />"""
                    case _ => ""
                }
                f"""<div style="position: absolute; left: $xPct%2.2f%%; top: $yPct%2.2f%%; transform: translate(-50%%, -50%%); height: calc(var(--moon-h, 60vh) * $frac%1.4f); width: auto; pointer-events: none;">
                    <img src="$src" title="$display" style="height: 100%%; width: auto; filter: drop-shadow(0 0 0.4em rgba(0,0,0,0.95));" />$hpOverlay</div>"""
            }).mkString("")
            // Full-cover layer over the moon disc. Sprite heights inside are sized
            // in absolute px via --moon-h (set by the moon <img> onload/resize),
            // so this layer does NOT need a definite height itself.
            val figureLayer = if (count > 0)
                s"""<div style="position: absolute; top: 0; left: 0; right: 0; bottom: 0; pointer-events: none; overflow: hidden;">$unitFigures</div>"""
            else ""
            val emptyCaption = if (count == 0)
                s"""<div style="position: absolute; bottom: 6%; left: 0; right: 0; text-align: center; color: #c8a84b; text-shadow: 0 0 4px black, 0 0 4px black; font-size: 1.4em;">The Moon is empty.</div>"""
            else ""
            // Transparent backdrop. The outer table has no background. The
            // moon image is sized so its FULL height fits inside the overlay
            // pane (which is the map pane, 60vw × 60vh). max-height: 100%
            // refers to the table cell, which fills the overlay container.
            // height: 100% on html/body chain via the cell forces the image
            // to be capped by the cell's available height; max-width: 100%
            // also caps it horizontally. Using object-fit-style sizing keeps
            // the moon centered with no letterboxing color.
            s"""<table style="background: transparent; width: 100%; height: 100%; border-collapse: collapse;">
              <tbody>
                <tr>
                  <td style="text-align: center; vertical-align: middle; padding: 0; background: transparent;">
                    <div style="position: relative; display: inline-block; max-width: 100%; max-height: 100%;">
                      <img src="$moonSrc" style="display: block; max-width: 100%; max-height: 60vh; width: auto; height: auto; background: transparent;"
                           onload="var img=this; var set=function(){var s=img.parentElement; if(s) s.style.setProperty('--moon-h', img.getBoundingClientRect().height+'px');}; set(); if(window.ResizeObserver){new ResizeObserver(set).observe(img);} else {window.addEventListener('resize', set);}" />
                      $figureLayer
                      $emptyCaption
                    </div>
                  </td>
                </tr>
              </tbody>
            </table>"""
    }

    def roaOverlay() : String = {
            val pos = RitualTrackOverlay.positions
            val marker = RitualTrackOverlay.markerIndex
            val history = RitualTrackOverlay.ritualHistory
            val trackLen = RitualTrackOverlay.trackLength
            val imgSrc = imageSource(RitualTrackOverlay.trackImageId)

            val markerDiv = if (marker < pos.length) {
                val (mx, my) = pos(marker)
                val isID = marker == pos.length - 1
                if (isID) {
                    // Ellipse centered on the stored ID position (which points to center of "Instant Death" text).
                    // width=20% of track width; aspect-ratio=3.0 gives correct height across all track aspect ratios.
                    s"""<div style="
                        position: absolute;
                        left: ${mx}%;
                        top: ${my}%;
                        width: 20%;
                        aspect-ratio: 3.0;
                        transform: translate(-50%, -50%);
                        border-radius: 50%;
                        border: 0.18em solid #ff2020;
                        box-shadow: 0 0 0.5em 0.2em rgba(255,32,32,0.8), inset 0 0 0.3em rgba(255,32,32,0.3);
                        box-sizing: border-box;
                        pointer-events: none;">
                    </div>"""
                } else {
                    s"""<div style="
                        position: absolute;
                        left: ${mx}%;
                        top: ${my}%;
                        width: 8%;
                        aspect-ratio: 1;
                        transform: translate(-50%, -50%);
                        border-radius: 50%;
                        border: 0.18em solid #ff2020;
                        box-shadow: 0 0 0.5em 0.2em rgba(255,32,32,0.8), inset 0 0 0.3em rgba(255,32,32,0.3);
                        box-sizing: border-box;
                        pointer-events: none;">
                    </div>"""
                }
            } else ""

            val ceremony = RitualTrackOverlay.ritualHistoryCeremony
            val glyphs = history.indexed./ { (style, i) =>
                val isID = i >= trackLen - 1
                // ID glyphs anchor to circle 10 (second-to-last position) and extend right
                val (gx, gy) =
                    if (isID) pos(math.min(trackLen - 2, pos.length - 1))
                    else pos(math.min(i, pos.length - 1))
                val extraOffset = if (isID) (i - (trackLen - 1)) * 9.0 + 7.0 else 0.0
                val finalX = gx + extraOffset
                val isCeremony = i < ceremony.length && ceremony(i)
                // Firstborn (FB) Bug fix Round 3: FB map glyph was shrunk to 60x60 (60% of normal)
                // so the faction icon on the map wouldn't dominate the region, but the RoA track
                // uses a separate render context — the map size change left FB's RoA track marker
                // looking tiny next to every other faction's glyph. Bump FB's RoA track glyph width
                // by 30% (6% -> 7.8%) ONLY on the RoA track; the map render still uses 60x60.
                val glyphWidthPct = if (style == "fb") "7.8%" else "6%"
                if (isCeremony) {
                    val factionColor = style match {
                        case "gc" => "#77a055"
                        case "cc" => "#4977b3"
                        case "bg" => "#cd3233"
                        case "ys" => "#ffd000"
                        case "ww" => "#88a9be"
                        case "sl" => "#db6a33"
                        case "ow" => "#6c4296"
                        case "an" => "#47a5bc"
                        case "ts" => "#BDE0BC"
                        case "fb" => "#CB307E"
                        case "ds" => "#3A2825"
                        case "tt" => "#fc9ca0"
                        case "bb" => "#c8a84b"
                        case "dc" => "#F0EDA8"
                        case "fbe" => "#3d5f1c"
                        case "xss" => "#4a6b7a"
                        case "tb" => "#8b6914"
                        case "ti" => "#94382b"
                        case "cs" => "#d070d0"
                        case _    => "#888888"
                    }
                    val processing = CthulhuWarsSolo.Processing(None, None, None, |(factionColor))
                    val tintedCanvas = CthulhuWarsSolo.getTintedAsset("n-tulzscha", processing)
                    val tintedSrc = tintedCanvas.toDataURL("image/png")
                    s"""<img src="${tintedSrc}"
                        style="
                            position: absolute;
                            left: ${finalX}%;
                            top: ${gy}%;
                            width: ${glyphWidthPct};
                            height: auto;
                            transform: translate(-50%, -50%);
                            opacity: 0.9;
                            pointer-events: none;
                            filter: drop-shadow(0 0 0.15em rgba(0,0,0,0.9));" />"""
                } else {
                    s"""<img src="${imageSource(style + "-glyph")}"
                        style="
                            position: absolute;
                            left: ${finalX}%;
                            top: ${gy}%;
                            width: ${glyphWidthPct};
                            height: auto;
                            transform: translate(-50%, -50%);
                            opacity: 0.9;
                            pointer-events: none;
                            filter: drop-shadow(0 0 0.15em rgba(0,0,0,0.9));" />"""
                }
            }.mkString("")

            // Tombstalker (TS) Pure DH Hecatomb: render TS glyph markers on RoA track for rituals paid entirely with Death's Head
            val pureDHFixedY = RitualTrackOverlay.numPlayers match {
                case 3 => 28.0   // 3p: ID Y=51, one glyph height above
                case 5 => 17.0   // 5p: ID Y=40, one glyph height above
                case _ => 26.0   // 4p: ID Y=49, one glyph height above
            }
            val glyphWidth = 6.0
            var lastPureDHX : Double = -999.0
            var lastPureDHY : Double = -999.0
            val pureDHGlyphHtml = RitualTrackOverlay.tsPureDHMarkerIndices.map { idx =>
                val (baseX, _) = if (idx < pos.length) pos(idx) else pos(pos.length - 1)
                val dhY = pureDHFixedY
                // Check if last pure-DH glyph is in same spot — offset right if so
                val (finalX, finalY) =
                    if ((lastPureDHX - baseX).abs < 1.0 && (lastPureDHY - dhY).abs < 1.0)
                        (lastPureDHX + glyphWidth, dhY)
                    else
                        (baseX, dhY)
                lastPureDHX = finalX
                lastPureDHY = finalY
                s"""<img src="${imageSource("ts-glyph")}"
                    style="
                        position: absolute;
                        left: ${finalX}%;
                        top: ${finalY}%;
                        width: 6%;
                        height: auto;
                        transform: translate(-50%, -50%);
                        opacity: 0.85;
                        pointer-events: none;
                        filter: drop-shadow(0 0 0.15em rgba(0,0,0,0.9)) drop-shadow(0 0 0.3em rgba(100,255,100,0.6));" />"""
            }.mkString("")

            s"""<table style="background: rgba(0,0,0,0.85); width: 100%;">
              <tbody>
                <tr>
                  <td style="text-align: center; vertical-align: middle; padding: 1.5em 0.5em;">
                    <div style="position: relative; display: inline-block; max-width: 100%;">
                      <img src="${imgSrc}"
                           style="display: block; width: 100%; height: auto;" />
                      ${markerDiv}
                      ${glyphs}
                      ${pureDHGlyphHtml}
                    </div>
                  </td>
                </tr>
              </tbody>
            </table>"""
    }

    def xssTbOverlay(s : $[Any]) : String = { println("xssTbOverlay called with: " + s.mkString(",")); s match {
        case $("XSS") =>
            faction(XSS, "info:xss-background", Condensation, "Doom Phase",
            "Eliminate two of your Units in a Single Area to place a Unit with Cost equal to the combined cost of the Units eliminated in that Area.",
            $(), $(
            (Acolyte,           XSSValues.Acolyte_count, "1", "0", s"""<div class=p>Spellbook: ${reference(XSS, FrozenSolid)}</div>"""),
            (AmphibianCrawler,  XSSValues.AmphibianCrawler_count, "" + XSSValues.AmphibianCrawler_cost, "" + XSSValues.AmphibianCrawler_combat, s"""<div class=p>Spellbook: ${reference(XSS, TorrentialDownpour)}</div>"""),
            (Twister,           XSSValues.Twister_count, "" + XSSValues.Twister_cost, "1-3", s"""<div class=p>Combat is 3 in Land Areas. Spellbook: Katabatic Winds</div>"""),
            (EyeOfTheStorm,     XSSValues.EyeOfTheStorm_count, "" + XSSValues.EyeOfTheStorm_cost, "1-4", s"""<div class=p>Combat is 4 in Ocean/Sea Areas. Spellbook: ${reference(XSS, Tsunami)}</div>"""),
            (Petrichor,         XSSValues.Petrichor_count, "" + XSSValues.Petrichor_awakenCost, "?", s"""
                <div class=p>${cost(s"How to Awaken ${Petrichor.name}:")}</div>
                <div class=p>${cost("1)")} You must control a Unit which Costs 3 or More.</div>
                <div class=p>${cost("2)")} Pay ${power(XSSValues.Petrichor_awakenCost)}. ${Petrichor.name} appears in an Area with one of those Units.</div>
                <div class=p>${combat} Equals the count of XSS Units in play with Cost 2 or greater (includes Petrichor).</div>
                <div class=p><span class=ability-color>Distant Thunderclap</span> ${cost("(Post-Battle, Optional):")} You may assign your excess Pains to yourself. If no participating Units remain in the Battle Area and your opponent had a non-Cultist Unit present, gain an Elder Sign.</div>
                <div class=p>Spellbooks: ${reference(XSS, StaticAccumulator)}, ${reference(XSS, CloudOfAshes)}</div>""")
        ), setup = true)
        case $("XSS", "Setup") => requirement("After Firstborn, 8 Power, 6 Acolytes and a Controlled Gate in an empty Sea Area with no Faction Glyph.")
        case $("XSS", PetrichorBattlesAloneReq.text) => requirement("Petrichor is alone (no other XSS Units) in a Battle.")
        case $("XSS", FourGlyphFootprintReq.text) => requirement("Have Units in 4 Areas with Faction Glyphs (any in-game or off-board core faction's Start Area / Glyph).")
        case $("XSS", SeaGatesReq.text) => requirement("Control 3 Gates in Ocean/Sea Areas.<br/><br/>*These Spellbooks may also be fulfilled by Controlling 3 Gates in Areas with Faction Glyphs.")
        case $("XSS", LandGatesReq.text) => requirement("Control 3 Gates in Land Areas.<br/><br/>*These Spellbooks may also be fulfilled by Controlling 3 Gates in Areas with Faction Glyphs.")
        case $("XSS", MonsterMassReq.text) => requirement("Have 10 Cost worth of Monsters in Play (sum of Monster Costs on map).")
        case $("XSS", AwakenPetrichorReq.text) => requirement("Awaken Petrichor.")
        case $("XSS", KatabaticWinds.name) => spellbook(KatabaticWinds.name, "Ongoing", "When you drop to 0 Power during the Action Phase, Move any number of Twisters from Land Areas into a Single Sea Area.")
        case $("XSS", StaticAccumulator.name) => spellbook(StaticAccumulator.name, "Pre-Battle", "If Petrichor is Present, Move up to 4 Total Cost worth of your Units from Adjacent Areas into the Battle Area.")
        case $("XSS", CloudOfAshes.name) => spellbook(CloudOfAshes.name, "Post-Battle", "Choose one of your Monsters that Died and place it on your Faction Card. During the Doom Phase, return one of those Monsters to an Area with your Controlled Gate and return the rest to your Pool.")
        case $("XSS", Tsunami.name) => spellbook(Tsunami.name, s"Action: Cost ${XSSValues.Tsunami_cost}", "Move an Eye of the Storm and any number of your other Units in the same Sea Area into an adjacent Land Area.")
        case $("XSS", FrozenSolid.name) => spellbook(FrozenSolid.name, "Ongoing", "Your Acolytes controlling Gates in Areas with Faction Glyphs cannot be Captured by Monsters.")
        case $("XSS", TorrentialDownpour.name) => spellbook(TorrentialDownpour.name, "Gather Power Phase", "Gain 1 Power if you have Amphibian Crawlers in both Land and Sea Areas. Gain an Additional Power for each of those Units at Enemy Controlled Gates.")
        case $("TB") =>
            faction(TB, "info:tb-background", ThousandWrithingMaws, "Ongoing",
            "2 Power Action: may Recruit/Summon two upto 2 Cost Units of same type.",
            $(Stalk, Autotomy, Subterrane, Grasp, Ensnare, PsychicShriek), $(
            (Cadavolyte,        6, "2", "0", s"""<div class=p>Acolyte, but Gathers 0 Power</div>"""),
            (Tentacle,         10, "2", "0", s"""<div class=p>Cultist. CANNOT Build/Control Gates nor be Captured; Gathers 1 Power per Area containing Tentacle${tbTentacleAreaNote}.</div>"""),
            (Chthonian,         5, "2", "1", s"""<div class=p>Monster</div>"""),
            (ShuddeMellHead,    1, "8", calc(g => { implicit val gg : Game = g; 3 * (TB.all(ShuddeMellHead).not(Zeroed).num + TB.all(ShuddeMellSegment).not(Zeroed).num) }), s"""
                <div class=p>${cost("How to Awaken Shudde M'ell:")}</div>
                <div class=p>${cost("1)")} The Mantle must be in play.</div>
                <div class=p>${cost("2)")} Pay ${power(8)}. Shudde M'ell (Head) appears on the Mantle.</div>
                <div class=p>${combat} 3 per Part in play (Head + Segments). Up to 4 Parts = up to 12 Combat.</div>"""),
            (ShuddeMellSegment, 3, "0", "0", s"""<div class=p>GOO Part. Placed via Behemoth or Autotomy.</div>""")
        ), footer = s"""<div class=p>${ref(Behemoth)} <span class=cost-color>(Ongoing, after Shudde M'ell Awakened):</span> Whenever your Power reaches 0, place a Segment from Pool on the Mantle. The Head and Segments are Parts of Shudde M'ell, but are Moved/Pained/Killed as separate Units.</div><div class=p>${ref(AbyssalCline)} <span class=cost-color>(Unlimited Action: 0 Cost):</span> Before your Action, any Part may Move from anywhere to the Mantle.</div>""", setup = true, uniqueLink = true)
        case $("TB", "Setup") => requirement("Setup first. 8 Power. 8 Tentacles, in any 8 different Map Areas. (The Mantle, your Start Area, starts not in play but in your pool.)")
        case $("TB", ThousandWrithingMaws.name) => spellbook(ThousandWrithingMaws.name, "Ongoing, not optional", "Tentacles cannot Build nor Control Gates, nor be Captured. Gain no Power from the Cadavolytes during Gather Power, but gain 1 Power per Area containing a Tentacle. 2 Power Action: may Recruit/Summon two up to 2-Cost Units of the same type.")
        case $("TB", OverlayMantleReq.text) => requirement("Control Gates in 2 adjacent Areas. Then overlay the Mantle Area on (at least) those 2 Areas. Transfer one of the Gates (and it's Cultist) to the Mantle.")
        case $("TB", TenTentaclesReq.text) => requirement("There are 10 Tentacles in play.")
        case $("TB", RemoveGatePlaceChthonianReq.text) => requirement("Anytime, gain 2 Power, then remove a Gate you Control, and place a Chthonian in an Area your Unit(s) occupy.")
        case $("TB", GatesAtGOOsReq.text) => requirement("As an Action, pay 8 Power. In each Area containing a Great Old One Unit, place a Gate. Gain 1 Power per Gate just placed.")
        case $("TB", AwakenShuddeMellReq.text) => requirement("Awaken Shudde M'ell.")
        case $("TB", ShuddeMellInThreeGlyphsReq.text) => requirement("Shudde Mell is simultaneously in Glyph Areas /^\\ and (*) and ||| (or pay 6 Power as an Action).")
        case $("TB", Stalk.name) => spellbook(Stalk.name, "Ongoing", "Immediately after any faction's Move Action, you may relocate a single Cultist to a Moved Unit's Area.")
        case $("TB", Autotomy.name) => spellbook(Autotomy.name, "Post-Battle, Shudde M'ell", "In Unlimited Battles on your turn with Head present, apply 1 received* Kill to any Segment in play. IF YOU DO: 1. Gain 1 Elder Sign per Segment in pool; and 2. Ignore Pains, but Retreat all your Units not Killed/Eliminated from Battle Area to 1 adjacent Area. TURN-END: place all Segments from pool on the Mantle. <i>*(transfers YS Vengeance Kill from Head)</i>")
        case $("TB", Subterrane.name) => spellbook(Subterrane.name, "Ongoing", "For your Units only, any Tentacle's Area and the Mantle can be adjacent (eg. for Move, Pain).")
        case $("TB", Grasp.name) => spellbook(Grasp.name, "Battle", "If any Chthonians in Battle Area, add +1 Combat Dice per adjacent Area containing a Tentacle (Maximum of +4).")
        case $("TB", Ensnare.name) => spellbook(Ensnare.name, "Action: Cost 1", "Choose enemy in Area with Tentacle. Roll 1 D6 die. From that Area to Shudde M'ell's Head Area, the enemy must Relocate a number of their Units equal to the lesser of: the die roll; or their Power. On any Faction, you may use this only once per Action Phase.")
        case $("TB", PsychicShriek.name) => spellbook(PsychicShriek.name, "Action: Cost 1", "If Mantle in play, choose enemy (not Hibernating). Roll 2 D6 dice. They Retreat a number of their Units equal to the lesser of: the dice roll; or 2x their Power; to Areas that did not contain their Units just prior to the Shriek, nor contain your Gates. On any Faction, you may use this only once per Action Phase.")
        case _ => ""
    }}

    def combat = s"<span class=combat-color>Combat:</span>"

    def cost(s : String) = s"<span class=cost-color>${s}</span>"

    // Live-calculated faction-card field: when a game is in progress, show the
    // unit's actual current cost/combat (computed from live game state) instead
    // of a "?" placeholder; when no game is active, fall back to "?".
    // Owner directive: for variable cost/combat units these MUST be calculated
    // fields, never a bare "?".
    def calc(f : Game => Int) : String = Overlays.currentGame match {
        case Some(g) => f(g).toString
        case None    => "?"
    }

    // Burrowers Beneath Tentacle Notes: live count of Areas currently containing a
    // Tentacle, shown in brackets after the Notes text; blank when no game is active.
    def tbTentacleAreaNote : String = Overlays.currentGame match {
        case Some(g) => { implicit val gg : Game = g; ", (Now " + TB.onMap(Tentacle)./(_.region).distinct.num + ")" }
        case None    => ""
    }

    def power(n : Int) = cost(s"${n} Power")

    def loyaltyCard(name : String, quantity : Int, cost : Int, combat : Int, obtainText : String, ability : String, phase : String, abilityText : String) = s"""
        <table class="loyalty-card-table">
            <thead>
                <tr>
                    <th style=width:10%>
                    </th>
                    <th style=width:80%>
                    </th>
                    <th style=width:10%>
                    </th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td>
                    </td>
                    <td>
                        <div class="h1 black-border" style="margin-right: -3ex; margin-left: -3ex; "><span class="h2 abaddon nt">${name}<sup><span class="deh3 nt">(${quantity.toString})</span></sup></span></div>
                        <img class="img" src="${imageSource("info:" + "n-" + name.toLowerCase.replaceAll("\\s*\\([^)]*\\)", "").replace("'", "").replace(" ", "-").stripSuffix("-"))}">
                        <div>&nbsp;</div>
                        <div>
                            <span class="cost-color black-border">Cost: ${cost.toString}</span>
                        </div>
                        <div>
                            <span class="combat-color black-border">Combat: ${combat.toString}</span>
                        </div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="nt">${obtainText}</span>
                        </div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="ability-color">${ability} </span><span class="cost-color">(${phase})</span><span class="nt">: ${abilityText}</span>
                        </div>
                    </td>
                    <td>
                    </td>
                </tr>
                <tr>
                    <td>
                    </td>
                    <td>
                    </td>
                    <td>
                    </td>
                </tr>
            </tbody>
        </table>"""

    // Dunwich Horror — Whateley Clan loyalty card overlay. Two ability blocks, an explicit
    // image slug (Lavinia shares a name with another neutral, so the slug can't be derived
    // from the name), and the shared "How to Recruit Whateley Clan" footer.
    def loyaltyCardWhateley(name : String, slug : String, cost : Int, combat : Int, ability1 : String, phase1 : String, text1 : String, ability2 : String, phase2 : String, text2 : String, markerHtml : String = "", ability2Unavailable : |[String] = None) = { val dim2 = ability2Unavailable.any.??(" dimmed"); s"""
        <table class="loyalty-card-table">
            <thead>
                <tr>
                    <th style=width:10%></th>
                    <th style=width:80%></th>
                    <th style=width:10%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border" style="margin-right: -3ex; margin-left: -3ex; "><span class="h2 abaddon nt">${name}</span></div>
                        ${if (name == "Junior Whateley") "<div class='black-border' style='margin-right: -3ex; margin-left: -3ex;'><span class='h2 abaddon nt'>(Terror)</span></div>" else ""}
                        <img class="img" src="${imageSource("info:n-" + slug)}">
                        <div>&nbsp;</div>
                        <div><span class="cost-color black-border">Cost: ${cost.toString} Power</span></div>
                        <div><span class="combat-color black-border">Combat: ${combat.toString}</span></div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="ability-color">${ability1} </span><span class="cost-color">(${phase1})</span><span class="nt">: ${text1}</span>
                        </div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="ability-color${dim2}">${ability2} </span><span class="cost-color${dim2}">(${phase2})</span><span class="nt${dim2}">: ${text2}</span>${ability2Unavailable./(t => "<div><span class=\"nt\">" + t + "</span></div>").|("")}
                        </div>
                        ${markerHtml}
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="cost-color">(Doom Phase)</span><span class="nt">: see </span><span class="ability-color pointer" onclick="onExternalClick('How to Recruit Whateley Clan')">How to Recruit Whateley Clan</span><span class="nt">.</span>
                        </div>
                    </td>
                    <td></td>
                </tr>
            </tbody>
        </table>""" }

    // Wilbur Whateley pop-up marker — a shrunk Gate image with the stored-Gate count
    // (Yr and Nhnngr) overlaid, banked on his Loyalty Card. Reads the live count from
    // Overlays.currentGame; hidden when zero or no game is active.
    def wilburGateMarker : String = Overlays.currentGame match {
        case Some(g) if g.wilburStoredGates > 0 =>
            val n = g.wilburStoredGates
            s"""<div>&nbsp;</div>
                <div class="black-border" style="text-align:center;">
                    <span style="position:relative;display:inline-block;">
                        <img src="${imageSource("gate")}" style="height:10vh;height:10dvh;width:auto;" />
                        <span style="position:absolute;top:50%;left:50%;transform:translate(-50%,-50%);font:bold 4vh 'Bohemian Typewriter',monospace;color:#fff;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;">${n}</span>
                    </span>
                    <div><span class="nt">Gates stored (Yr and Nhnngr)</span></div>
                </div>"""
        case _ => ""
    }

    // Junior Whateley "Transmogrification" — greyed out (with a note) when no Great Old One,
    // iGOO, or Elder God is off the map to trade for. Same availability test as the action menu.
    // (The faction passed only affects who an unclaimed iGOO enters under, not whether any exist.)
    def juniorTransmogUnavailable : |[String] = Overlays.currentGame match {
        case Some(g) if g.factions.any && g.transmogGreatOldOnes(g.factions.head).none =>
            Some("No applicable units available to awaken.")
        case _ => None
    }

    // Junior Whateley pop-up marker — a small pink circle (matching his pink base) with the
    // growth-token count overlaid. Reads the live count from Overlays.currentGame.
    def juniorTokenMarker : String = Overlays.currentGame match {
        case Some(g) if g.juniorTokens > 0 =>
            val n = g.juniorTokens
            s"""<div>&nbsp;</div>
                <div class="black-border" style="text-align:center;">
                    <span style="display:inline-flex;align-items:center;justify-content:center;width:10vh;width:10dvh;height:10vh;height:10dvh;border-radius:50%;background:#CB307E;border:0.4vh solid #7a1a4a;">
                        <span style="font:bold 4vh 'Bohemian Typewriter',monospace;color:#fff;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;">${n}</span>
                    </span>
                    <div><span class="nt">Growth tokens</span></div>
                </div>"""
        case _ => ""
    }

    // Dunwich Horror — shared "How to Recruit Whateley Clan" common text (the back of all
    // four Whateley cards). Standalone overlay reached from each Whateley card's clickable
    // link; verbatim from necronomicon.app/neutral-expansions/the-dunwich-horror.
    def whateleyClanCommonText = s"""
        <table class="loyalty-card-table">
            <thead>
                <tr>
                    <th style=width:10%></th>
                    <th style=width:80%></th>
                    <th style=width:10%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border" style="margin-right: -3ex; margin-left: -3ex; "><span class="h2 abaddon nt">How to Recruit Whateley Clan</span></div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="ability-color">Doom Phase</span><span class="nt">: In player order, each Faction can choose to recruit one Whateley in each Doom Phase. To do so, they must pay that Whateley's cost.</span>
                        </div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="nt">If the recruited Whateley is not yet in play, place it on the Map as the new owner wishes.</span>
                        </div>
                        <div>&nbsp;</div>
                        <div class="black-border">
                            <span class="nt">You can recruit a Whateley that is already in play! In this case, the former owner hands over the relevant Loyalty Card (the miniature remains in play in its current location). That Whateley is now yours until (possibly) the next Doom Phase.</span>
                        </div>
                    </td>
                    <td></td>
                </tr>
            </tbody>
        </table>"""

    // Round 8 Bug 40: added facedown parameter. When true, spellbook title and text
    // are shown with strikethrough (text-decoration: line-through) to indicate the
    // spellbook has been flipped facedown via Infernal Pact and its power is disabled.
    // Bloated Woman Velvet Fan: turn the packed sprite list "assetId|display|tint:screen:overlay;..."
    // (built in CthulhuWarsSolo when the BW loyalty-card icon is rendered) into a row of
    // tinted unit sprites for her overlay. Each sprite is tinted with the faction colour
    // triple carried in the entry, replayed through the same canvas tint engine the map
    // and Moon overlay use — so cultists, faction monsters and neutral monsters all render
    // correctly with no per-build faction table here. Missing assets are skipped.
    def bloatedWomanHeldHtml(spriteList : String) : String = {
        val entries = if (spriteList.trim.nonEmpty) spriteList.split(";").toList else List.empty
        val imgs = entries./(entry => {
            val parts = entry.split("\\|", 3)
            val assetId = if (parts.length > 0) parts(0).trim else ""
            val display = if (parts.length > 1) parts(1).trim else assetId
            val tintSpec = if (parts.length > 2) parts(2).trim else ""
            if (assetId.isEmpty || dom.document.getElementById(assetId) == null) ""
            else {
                val tp = tintSpec.split(":", -1)
                def comp(i : Int) : |[String] = if (tp.length > i && tp(i).nonEmpty) |(tp(i)) else None
                val tint = CthulhuWarsSolo.Processing(comp(0), comp(1), comp(2))
                val src = CthulhuWarsSolo.getTintedAsset(assetId, tint).toDataURL("image/png")
                s"""<img src="$src" title="$display" style="height:9vh;height:9dvh;width:auto;object-fit:contain;vertical-align:bottom;margin:0 0.4vh;" />"""
            }
        }).filter(_.nonEmpty)
        if (imgs.isEmpty) ""
        else s"""<div style="display:flex;flex-wrap:wrap;align-items:flex-end;justify-content:center;gap:0.3vh;">${imgs.mkString("")}</div>"""
    }

    def loyaltyCardIGOO(name : String, cost : String, combat : String, hasSpellbook : Boolean, obtainText : String, ability : String, abilityPhase : String, abilityText : String, spellbookRequirement : String, spellbook : String, spellbookPhase : String, spellbookText : String, facedown : Boolean = false, heldUnits : String = "") = {
        val dimmedClass = if (hasSpellbook) "" else " dimmed"
        val strikeStyle = if (facedown) " style=\"text-decoration: line-through\"" else ""
        s"""<table class="loyalty-card-table">
            <thead>
                <tr>
                    <th style="width:10%"></th>
                    <th style="width:38%"></th>
                    <th style="width:4%"></th>
                    <th style="width:38%"></th>
                    <th style="width:10%"></th>
                </tr>
            </thead>
            <tbody>
                <tr><td colspan="4">&nbsp;</td></tr>
                <tr><td colspan="4">&nbsp;</td></tr>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border" style="margin-right: -3ex; margin-left: -3ex; "><span class="h2 abaddon nt">${name}</span></div>
                        <img class="img" src="${imageSource("info:" + "n-" + name.toLowerCase.replaceAll("\\s*\\([^)]*\\)", "").replace("'", "").replace(" ", "-").stripSuffix("-"))}">
                        <div>&nbsp;</div>
                        <div>
                            <span class="cost-color black-border">Cost: ${cost}</span>
                        </div>
                        <div>
                            <span class="combat-color black-border">Combat: ${combat}</span>
                        </div>
                    </td>
                    <td></td>
                    <td>
                        <div class="black-border">
                            <span class="nt">${obtainText}</span>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td colspan="4">&nbsp;</td></tr>
                <tr>
                    <td></td>
                    <td>
                        <div class="black-border">
                            <span class="ability-color">${ability}</span>
                            <span class="cost-color"> (${abilityPhase})</span>
                            <span class="nt">: ${abilityText}</span>
                        </div>
                    </td>
                    <td></td>
                    <td>
                        ${if (heldUnits.nonEmpty) heldUnits + "<div>&nbsp;</div>" else ""}
                        <div class="black-border">
                            <span class="nt">${spellbookRequirement}:</span>
                        </div>
                        <div>&nbsp;</div>
                        <div class="black-border"${strikeStyle}>
                            <span class="ability-color$dimmedClass">${spellbook}</span>
                            <span class="cost-color$dimmedClass"> (${spellbookPhase})</span>
                            <span class="nt$dimmedClass">: ${spellbookText}</span>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td colspan="4">&nbsp;</td></tr>
                <tr><td colspan="4">&nbsp;</td></tr>
            </tbody>
        </table>"""
    }

    def libraryHintCard() = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:10%></th>
                    <th style=width:80%></th>
                    <th style=width:10%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border"><span class="lb inline-block">Library at Celaeno</span></div>
                        <div class="white-border">
                            <div class="p black-border"><span class="ability-color">First Doom Phase Only</span> <span class="nt">&mdash; Gates appear at Library Tome Areas, if not already present</span></div>
                            <div class="p black-border"><span class="ability-color">All Doom Phases</span> <span class="nt">&mdash; Each player receives a silence token</span></div>
                            <div class="p black-border"><span class="ability-color">All Gather Power Phases</span> <span class="nt">&mdash; Each player loses any remaining silence token</span></div>
                        </div>
                        <div>&nbsp;</div>
                        <div class="h1 black-border"><span class="lb inline-block">Stairwells</span></div>
                        <div class="white-border">
                            <div class="p nt black-border">Certain Areas contain Stairwells; these are lettered A&ndash;F on each floor. These Areas are adjacent to their matching Areas on the other level. For instance, in the 3-Player side of the Lower Floor, the Chamber of Apkallu contains Stairwell D. It is therefore adjacent to the Area of Barrier of Naach-Tith, which is also marked with a D but is on the Upper Floor (for both 3- and 5-player sides).</div>
                            <div class="p nt black-border">A Pained Unit in a Stairwell Area can go through the Stairwell to the other Floor, because these Areas are adjacent for all purposes.</div>
                        </div>
                        <div>&nbsp;</div>
                        <div class="h1 black-border"><span class="lb inline-block">Archways</span></div>
                        <div class="white-border">
                            <div class="p nt black-border">Several Areas contain Archways. These are similar to Stairwells, except that they are not lettered. For purposes of the Move Action and movement-type abilities, each Archway Area is adjacent to EVERY OTHER Archway Area on both Floors of the Library.</div>
                            <div class="p nt black-border">However, unlike the Stairwells, the Archways are NOT adjacent when being Pained or Retreated. Players using other movement-type abilities to travel may do so freely between the two boards. For instance, Shub-Niggurath can Avatar to either side, Crawling Chaos Hunting Horrors can use Seek and Destroy to access either board, Cthulhu can use Submerge to hit both boards, etc.</div>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td></td><td></td><td></td></tr>
            </tbody>
        </table>"""

    def mapUnitOverlay(name : String, rulesText : String, dieText : String) = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:15%></th>
                    <th style=width:70%></th>
                    <th style=width:15%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border"><span class="lb inline-block">${name}</span></div>
                        <div class="black-border"><span class="cost-color">Action Cost: 0</span></div>
                        <div>
                            ${rulesText}
                            <div class="p black-border"><span class="cost-color">${dieText}</span></div>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td></td><td></td><td></td></tr>
            </tbody>
        </table>"""

    // Yuggoth map: image + rules-text popup, same spellbook-table shell as tomeOverlay/
    // mapUnitOverlay but with the reference image (wiki art) shown above the text.
    def yuggothIconOverlay(name : String, imgKey : String, text : String, imgHeight : String = "20vh") = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:15%></th>
                    <th style=width:70%></th>
                    <th style=width:15%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border"><span class="lb inline-block">${name}</span></div>
                        ${if (imgKey == "") "" else s"""<div style="text-align:center;"><img class="img" src="${imageSource(imgKey)}" style="max-height:${imgHeight};max-height:${imgHeight.replace("vh","dvh")};width:auto;"></div>"""}
                        <div class="white-border">
                            <div class="bt white-glow">${text}</div>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td></td><td></td><td></td></tr>
            </tbody>
        </table>"""

    // Yuggoth Watcher: special overlay with status text to the right of the image
    def yuggothWatcherOverlay(name : String, imgKey : String, statusText : String, text : String, imgHeight : String = "20vh") = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:15%></th>
                    <th style=width:70%></th>
                    <th style=width:15%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border"><span class="lb inline-block">${name}</span></div>
                        <div style="display:flex;align-items:center;justify-content:center;gap:2em;">
                            <img class="img" src="${imageSource(imgKey)}" style="max-height:${imgHeight};max-height:${imgHeight.replace("vh","dvh")};width:auto;">
                            <div style="display:flex;flex-direction:column;gap:0.5em;">${statusText}</div>
                        </div>
                        <div class="white-border">
                            <div class="bt white-glow">${text}</div>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td></td><td></td><td></td></tr>
            </tbody>
        </table>"""

    def tomeOverlay(name : String, phase : String, text : String, faceUp : Boolean = true) = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:15%></th>
                    <th style=width:70%></th>
                    <th style=width:15%></th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border"><span class="lb inline-block">${name}</span> <span class="cost-color inline-block">${if (phase.nonEmpty) "(" + phase + ")" else ""}</span></div>
                        <div class="white-border">
                            <div class="nt black-border" ${if (!faceUp) "style='opacity:0.4'" else ""}>${text}</div>
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td></td><td></td><td></td></tr>
            </tbody>
        </table>"""

    def spellbookRows(name : String, phase : String, text : String) = s"""
                <tr>
                    <td></td>
                    <td>
                        <div class="h1 black-border" style="margin-right: -3ex; margin-left: -3ex; "><span class="ability-color inline-block">${name}</span> <span class="cost-color inline-block">(${phase})</span></div>
                        <div class="white-border">
                            ${text}
                        </div>
                    </td>
                    <td></td>
                </tr>
                <tr><td></td><td></td><td></td></tr>"""

    def multiSpellbook(prefix : String, entries : (String, String, String)*) = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:20%></th>
                    <th style=width:60%></th>
                    <th style=width:20%></th>
                </tr>
            </thead>
            <tbody>
                ${prefix}
                ${entries./{ case (n, p, t) => spellbookRows(n, p, t) }.mkString("")}
            </tbody>
        </table>"""

    def spellbook(name : String, phase : String, text : String) = s"""
        <table class="spellbook-table" style="">
            <thead>
                <tr>
                    <th style=width:20%>
                    </th>
                    <th style=width:60%>
                    </th>
                    <th style=width:20%>
                    </th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td>
                    </td>
                    <td>
                        <div class="h1 black-border" style="margin-right: -3ex; margin-left: -3ex; "><span class="ability-color inline-block">${name}</span> <span class="cost-color inline-block">(${phase})</span></div>
                        <div class="white-border">
                            ${text}
                        </div>
                    </td>
                    <td>
                    </td>
                </tr>
                <tr>
                    <td>
                    </td>
                    <td>
                    </td>
                    <td>
                    </td>
                </tr>
            </tbody>
        </table>"""

    // The parchment strip holds a short text; a long one gets the large card.
    def requirement(text : String) : String = if (text.replaceAll("<[^>]*>", "").length > 130) rulesCard("", text) else s"""
        <table class="requirement-table" style="">
            <tbody>
                <tr>
                    <td class="req-side"></td>
                    <td style="vertical-align:middle; text-align:center;">
                        <div class="white-border">
                            <div>${text}</div>
                        </div>
                    </td>
                    <td class="req-side"></td>
                </tr>
            </tbody>
        </table>"""

    // A rules card with several paragraphs: the large card, with a wider column than a Spellbook's.
    def rulesCard(heading : String, paragraphs : String*) = s"""
        <table class="spellbook-table" style="">
            <tbody>
                <tr>
                    <td style="width:12%"></td>
                    <td style="width:76%; vertical-align:middle; text-align:center;">
                        ${(heading != "").??(s"""<div class="h1 black-border"><span class="lb inline-block">${heading}</span></div>""")}
                        <div class="white-border">
                            ${paragraphs./(p => "<div class=p>" + p + "</div>").mkString("")}
                        </div>
                    </td>
                    <td style="width:12%"></td>
                </tr>
            </tbody>
        </table>"""

    def ref(spellbook : Spellbook) = s"""<span class=ability-color>${spellbook.name}</span>"""

    def reference(f : Faction, spellbook : Spellbook) = s"""<span class="ability-color pointer" onclick="onExternalClick('${f.short}', '${spellbook.name.replace("'", "\\'")}')">${spellbook.name}</span>"""

    def anFactionOverlay(altSB : Boolean) = {
        // Dematerialization is AN's Unique Ability (Ongoing) — same in BOTH the standard
        // and alternate-spellbook variants. UnholyGround/Consecration/WorshipServices
        // (standard) and HolyGround/Sanguinessence/Crusade (alt-variant) are SPELLBOOKS,
        // not the Special Ability, and are referenced in the unit descriptions below.
        val abilityPhase = "Doom Phase"
        val abilityText  = "Relocate any or all of your own Units from one Area to a single other Area, anywhere on the Map."

        // The Cathedral description changes based on which spellbook variant is active
        val cathedralSBs = if (altSB) {
            s"""${reference(AN, HolyGround)}, ${reference(AN, Sanguinessence)}, ${reference(AN, Crusade)}"""
        } else {
            s"""${reference(AN, WorshipServices)}, ${reference(AN, Consecration)}, ${reference(AN, UnholyGround)}"""
        }

        faction(AN, "info:an-background", Dematerialization, abilityPhase, abilityText,
            $, $(
            (Acolyte,    6,   "1",   "0", s""""""),
            (UnMan,      3, "3/0",   "0", s"""<div class=p><span class=cost-color>Cost:</span> 0 with ${reference(AN, Festival)}</div>"""),
            (Reanimated, 3, "4/1",   "2", s"""<div class=p><span class=cost-color>Cost:</span> 1 with ${reference(AN, Brainless)}</div>"""),
            (Yothan,     3, "6/3",   "7", s"""<div class=p><span class=cost-color>Cost:</span> 3 with ${reference(AN, Extinction)}</div>"""),
            (Cathedral,  4, "3/1", "n/a", s"""
                <div class=p>You may use the Create Gate Action to Create Cathedrals instead of Gates.</div>
                <div class=p>${cost("Cost:")} 1 if built not adjacent to another Cathedral</div>
                <div class=p>Spellbooks: ${cathedralSBs}</div>
                <div class=p>${cost("Special:")} If all 4 Cathedrals are in play, you may Awaken an Independent Great Old One without your own Great Old One (when Awakening Cthugha this way, just pay 6 Power).</div>"""
            )
        ), setup = true)
    }

    def slFactionOverlay(easierSBR : Boolean, energyNexusPreBattle : Boolean) = {
        def slRef(sb : Spellbook) = {
            val extra = sb match {
                case EnergyNexus if energyNexusPreBattle => ", true"
                case _ => ""
            }
            s"""<span class="ability-color pointer" onclick="onExternalClick('SL', '${sb.name}'$extra)">${sb.name}</span>"""
        }
        faction(SL, "info:sl-background", DeathFromBelow, "Doom Phase", "Place your lowest-cost Monster from your Pool into any Area containing at least 1 of your Units.",
            $(Burrow, CursedSlumber), $(
            (Acolyte,       6, "1", "0", ""),
            (Wizard,        2, "1", "0", s"""<div class=p>Spellbook: ${slRef(EnergyNexus)}</div>"""),
            (SerpentMan,    3, "2", "1", s"""<div class=p>Spellbook: ${slRef(AncientSorcery)}</div>"""),
            (FormlessSpawn, 4, "3", "?", s"""<div class=p>${combat} Equals count of Formless Spawns on the map, +1 if Tsathoggua is also on the map.</div>"""),
            (Tsathoggua,    1, "8", "?", s"""
                <div class=p>${cost(s"How to Awaken ${Tsathoggua.name}:")}</div>
                <div class=p>${cost("1)")} You must have a Formless Spawn on the map.</div>
                <div class=p>${cost("2)")} Pay ${power(8)}. Place Tsathoggua in the Area with the Formless Spawn.</div>
                <div class=p>${combat} Equals the opponent's current Power or 2, whichever is greater.</div>
                <div class=p>${ref(Lethargy)} ${cost("(Action: Cost 0):")} If Tsathoggua is in play, do nothing. This counts as an Action.</div>
                <div class=p>Spellbooks: ${slRef(DemandSacrifice)}, ${slRef(CaptureMonster)}</div>"""
            ),
        ))
    }

    // Avatar combat as DS.strength counts it: Thesis = the Azathoth marker, Antithesis = 8 minus it
    // (both "?" until Avatar Thesis sets the marker); Synthesis = this Battle's Azathoth die once rolled, else 3-8.
    def dsAvatarCombat(u : UnitClass) : String = Overlays.currentGame match {
        case Some(g) if g.factions.has(DS) =>
            implicit val gg : Game = g
            val markerSet = DS.needs(AwakenAvatarThesis).not
            u match {
                case AvatarThesis if markerSet => g.azathothTrack.toString
                case AvatarAntithesis if markerSet => (8 - g.azathothTrack).toString
                case AvatarSynthesis =>
                    val rolled = g.battle.exists(b => b.phase != AzathothCombatDiePhase && b.sides.has(DS) && DS.at(b.arena).exists(_.uclass == AvatarSynthesis))
                    if (rolled) g.azathothDieRoll.max(1).toString else "3-8"
                case _ => "?"
            }
        case _ => "?"
    }

    def dsFactionOverlay(altSB : Boolean) = {
        val thesisSB = if (altSB) reference(DS, DirectedEnergy) else reference(DS, UndirectedEnergy)
        val antithesisSB = if (altSB) reference(DS, FiendishSpawn) else reference(DS, FiendishGrowth)
        faction(DS, "info:ds-background", Psychosis, "Ongoing", "Psychosis (Action: Cost 0): You must have an Acolyte in your pool. Select an area that has no units from any faction. Place an acolyte from your pool there. During each Doom phase, flip ALL your face-down faction spellbooks face-up again.",
            $(Consummation), $(
            (Acolyte,       6, "1", "0", ""),
            (LarvaThesis,   3, "1", "0", s"<div class=p>${combat} 2 if Avatar Thesis is in play.</div>"),
            (LarvaAntithesis, 3, "1", "0", s"<div class=p>${combat} 2 if Avatar Antithesis is in play.</div>"),
            (LarvaSynthesis, 3, "1", "0", s"<div class=p>${combat} 2 if Avatar Synthesis is in play.</div>"),
            (ChaosGate, 1, "n/a", "n/a", s"<div class=p>Spellbook: ${reference(DS, ChaosGateSB)}</div>"),
            (AvatarThesis, 1, "?", dsAvatarCombat(AvatarThesis), s"""
                <div class=p>${cost("How to Awaken Avatar Thesis:")}</div>
                <div class=p>${cost("1)")} Set the Azathoth marker on the Doom track on any desired spot from 0 to 8.</div>
                <div class=p>${cost("2)")} Pay Power equal to the Azathoth marker's setting.</div>
                <div class=p>${cost("3)")} Each other player gains 1 Power OR choose an enemy player to gain 2 Power.</div>
                <div class=p>${combat} Equals the Azathoth marker's position.</div>
                <div class=p>Spellbooks: ${thesisSB}</div>
            """),
            (AvatarAntithesis, 1, "?", dsAvatarCombat(AvatarAntithesis), s"""
                <div class=p>${cost("How to Awaken Avatar Antithesis:")}</div>
                <div class=p>${cost("1)")} Avatar Thesis must have been Awakened (it need not be in play).</div>
                <div class=p>${cost("2)")} Pay Power equal to 8 minus the Azathoth marker's setting.</div>
                <div class=p>${cost("3)")} Each other player gains 1 Doom OR choose an enemy player who gains an Elder Sign.</div>
                <div class=p>${combat} Equals 8 minus the Azathoth marker's position.</div>
                <div class=p>Spellbooks: ${antithesisSB}</div>
            """),
            (AvatarSynthesis, 1, "8", dsAvatarCombat(AvatarSynthesis), s"""
                <div class=p>${cost(s"How to Awaken ${AvatarSynthesis.name}:")}</div>
                <div class=p>${cost("1)")} Both ${AvatarThesis.name} and ${AvatarAntithesis.name} must have been Awakened (they need not be in play).</div>
                <div class=p>${cost("2)")} Pay ${power(8)}.</div>
                <div class=p>${cost("3)")} Roll the Azathoth die. All enemies have 2 minutes to decide how to collectively lose that much Power and/or Doom, if they cannot agree then you win the game. In a 2-3 player game halve the die roll result (rounded up).</div>
                <div class=p>${combat} First roll the Azathoth die, then roll that many combat dice.</div>
                <div class=p>${ref(CosmicRuler)} ${cost("(Post-Battle):")} When any Avatar is choosen to recieve a Kill or Elimination, instead you can Eliminate another Avatar in its stead, from anywhere on the map.</div>
            """),
        ), setup = true)
    }

    def bbFactionOverlay(altSB : Boolean) = {
        // Lunacy is BB's Unique Ability (Ongoing) — same in BOTH the standard
        // and alternate-spellbook variants. Catabolism (standard) and Syzygy
        // (alt-variant) are SPELLBOOKS, not the Special Ability, and belong in
        // the Spellbooks list — not at the top of the faction card.
        val lunacyPhase = "Ongoing"
        val lunacyText  = "Spellbooks and abilities that affect Cultists can target Earth Cats as if they are Acolytes. They cannot be captured as Cultists nor can they create or control Gates. This ability is not optional."
        // When alternative spellbooks are chosen (altSB = true), show the alt variants
        // (Syzygy and Carnivore) in the top-level spellbooks section of the faction overlay.
        // When standard spellbooks are used (altSB = false), show only Catabolism.
        // Standard spellbooks: Catabolism, Zagazig, Savagery, Predator, Catnapping, Ailurophobia
        // Alt variants: Catabolism→Syzygy, Ailurophobia→Carnivore (4 unchanged)
        val spellbooksList = if (altSB) $(Syzygy, Carnivore) else $(Catabolism)
        val variantSpellbook = if (altSB) Syzygy else Catabolism
        faction(BB, "info:bb-background", Lunacy, lunacyPhase, lunacyText,
            spellbooksList, $(
            (EarthCat,      6, "1",  "0",  s"""<div class=p>Special: Generates 1 Power during the Gather Power Phase</div><div class=p>Spellbook: ${reference(BB, variantSpellbook)}</div>"""),
            (CatFromMars,   2, "2",  "1",  s"""<div class=p>Special: Generates 1 Power during the Gather Power Phase</div><div class=p>Spellbook: ${reference(BB, Zagazig)}</div>"""),
            (CatFromSaturn, 2, "3",  "2",  s"""<div class=p>Special: Generates 1 Power during the Gather Power Phase</div><div class=p>Spellbook: ${reference(BB, Savagery)}</div>"""),
            (CatFromUranus, 2, "4",  "3",  s"""<div class=p>Special: Generates 1 Power during the Gather Power Phase</div><div class=p>Spellbook: ${reference(BB, Predator)}</div>"""),
            (Bastet,        1, "6",  "1 Kill",  s"""
                <div class=p>${cost(s"How to Awaken ${Bastet.name}:")}</div>
                <div class=p>${cost("1)")} All your Cat varieties are in play.</div>
                <div class=p>${cost("2)")} Pay ${power(6)}.</div>
                <div class=p>${cost("3)")} Place ${Bastet.name} in an Area containing no enemy Units.</div>
                <div class=p>${combat} Add 1 Kill to your combat total (Bastet rolls no dice); the enemy must lower their Kill total by 1.</div>
                <div class=p>${reference(BB, RequiresAttention)} ${cost("(Doom Phase):")} During the Doom Phase, if Bastet is in an Area containing an enemy Cultist, you may perform a Ritual of Annihilation. For you, this adds exactly 4 Doom plus: if Bastet’s Area has an Enemy-Controlled Gate, gain <span class=es>1 Elder Sign</span>; if Bastet’s Area has an Enemy Great Old One, gain <span class=es>2 Elder Sign</span>. These rewards are additive.</div>""")
        ))
    }

    def csFactionOverlay() = {
        // All faction-card text below is VERBATIM from the Colour Out of Space
        // faction card (implementation guide §1.5–§1.10). The only intentional
        // change is the creator-requested reorder of Tulzscha's Awaken steps
        // (pay Power first — guide §1.3/§1.12/§4.6). Do not paraphrase.
        faction(CS, "info:cs-background", ChromaticPerversion, "Ongoing",
            s"Globules transform all standard gates in their regions to prismatic wells. Prismatic wells give ${CSValues.PrismaticWell_gatherPower} power during gather power, and may only summon excrescences. Any excrescence in a region with a controlled well is owned by the controller of that well.",
            $(Insanity, VermiculiteHypertrophy, CosmicLandfall, SpectralCollapse, EffulgentSacrifice, CoreExposure), $(
            (Acolyte,                 CSValues.Acolyte_count, "1", "0", ""),
            (Meteorite,               CSValues.Meteorite_count, "" + CSValues.Meteorite_cost, "" + CSValues.Meteorite_combat, s"""<div class=p>Spellbooks: ${reference(CS, Insanity)}, ${reference(CS, CosmicLandfall)}, ${reference(CS, CoreExposure)}</div>"""),
            (EffervescentExcrescence, CSValues.EffervescentExcrescence_count, "" + CSValues.EffervescentExcrescence_cost, "" + CSValues.EffervescentExcrescence_combat, s"""<div class=p>Spellbook: ${reference(CS, VermiculiteHypertrophy)}</div>"""),
            (LuminousGlobule,         CSValues.LuminousGlobule_count, "" + CSValues.LuminousGlobule_cost, "—", s"""<div class=p>Spellbooks: ${reference(CS, Insanity)}, ${reference(CS, VermiculiteHypertrophy)}, ${reference(CS, SpectralCollapse)}, ${reference(CS, CoreExposure)}, ${reference(CS, EffulgentSacrifice)}</div>"""),
            (CSTulzscha,              CSValues.Tulzscha_count, "" + CSValues.Tulzscha_awakenCost, calc(g => { implicit val gg : Game = g; 2 * CS.onMap(LuminousGlobule).not(Zeroed).num }), s"""
                <div class=p>${cost(s"How to Awaken ${CSTulzscha.name}:")}</div>
                <div class=p>${cost("1)")} Pay ${power(CSValues.Tulzscha_awakenCost)}.</div>
                <div class=p>${cost("2)")} In a region with a cultist and a globule, eliminate the cultist, and roll a die. If you roll a kill, eliminate the globule and take an <span class=es>elder sign</span>. Tulzscha appears in the region.</div>
                <div class=p>${combat} twice the globules on the map.</div>
                <div class=p>${reference(CS, CorruptedRending)} ${cost("(1 Power, Action):")} Choose a region with a globule or meteorite and at least 2 factions. Initiate a battle between 2 factions. You choose attacking faction.</div>"""),
            (PrismaticWell,           0, "—", "—", "")
        ), setup = true)
    }

    // Colour Out of Space (CS) — overlay dispatch helper (extracted from the giant
    // `info` match so that method stays under the JVM 64KB limit). Handles the
    // faction info card, the 6 spellbook-requirement panels, and the 6 spellbook /
    // ability info cards.
    // Colour Out of Space (CS) — overlay dispatch helper (extracted from the giant
    // `info` match so that method stays under the JVM 64KB limit). Handles the
    // faction info card, the 6 spellbook-requirement panels, and the 6 spellbook /
    // ability info cards.
    def csOverlay(s : $[Any]) : String = s match {
        case $("CS") => csFactionOverlay()

        // Verbatim faction-card / spellbook text (implementation guide §1.6, §1.8, §1.9, §1.10). Do not paraphrase.
        case $("CS", "Setup") => requirement("Start with 8 Power. Place 6 Acolytes and a Controlled Gate in an area with no faction glyph, after Ancients.")

        case $("CS", CSMeteoriteInEnemyStart.text)       => requirement("A meteorite exists in another player's starting area.")
        case $("CS", CSPrismaticWellExists.text)         => requirement("A prismatic well exists.")
        case $("CS", CSGlobuleEliminated.text)          => requirement("A globule is eliminated.")
        case $("CS", CSSacrificeGlobule.text)           => requirement("Sacrifice a globule as an action. If an enemy controls a well in its region, they gain 2 power.")
        case $("CS", CSEnemyControlsExcrescence.text)   => requirement("Another player controls an excrescence.")
        case $("CS", CSAwakenTulzscha.text)             => requirement("Awaken Tulzscha.")

        case $("CS", ChromaticPerversion.name)         => spellbook(ChromaticPerversion.name, "Ongoing (Faction Ability)", s"Globules transform all standard gates in their regions to prismatic wells. Prismatic wells give ${CSValues.PrismaticWell_gatherPower} power during gather power, and may only summon excrescences. Any excrescence in a region with a controlled well is owned by the controller of that well.")
        case $("CS", CorruptedRending.name)            => spellbook(CorruptedRending.name, "1 Power, Action (Faction Ability)", "Choose a region with a globule or meteorite and at least 2 factions. Initiate a battle between 2 factions. You choose attacking faction.")
        case $("CS", Insanity.name)                    => spellbook(Insanity.name, "Post Battle", "In areas with a meteorite or globule, extra, unapplied combat results are applied according to the following:<br>- Results against you are applied to the attacking faction<br>- Results in battles without you are applied to the rolling faction.")
        case $("CS", VermiculiteHypertrophy.name)      => spellbook(VermiculiteHypertrophy.name, s"Action: Cost ${CSValues.VermiculiteHypertrophy_cost}", s"You may summon an excrescence without a gate, by a cultist with a globule. Sacrifice that cultist. Effervescent Excrescences now have ${CSValues.VermiculiteHypertrophy_excrescenceCombat} combat and cannot be moved by any means. Any pain assigned to an excrescence is changed to a kill.")
        case $("CS", CosmicLandfall.name)              => spellbook(CosmicLandfall.name, "Ongoing", "Any time a GOO is awakened for 4 power or more, place a meteorite for free in any empty region of your choice (a region with no units).")
        case $("CS", SpectralCollapse.name)            => spellbook(SpectralCollapse.name, "Post Battle", s"If 1 or more units are killed or eliminated in any region with a globule, you, or either battle faction, may choose to eliminate the globule. If it is eliminated, roll a combat die. You collect ${CSValues.SpectralCollapse_doomPerPain} doom for pains, ${CSValues.SpectralCollapse_esPerKill} ES for kills.")
        case $("CS", EffulgentSacrifice.name)          => spellbook(EffulgentSacrifice.name, "Action: Cost 0", s"Any faction may take this action. In a region with a well controlled by a faction other than COoS, sacrifice your cultists in that region and eliminate the globule. Gain ${CSValues.EffulgentSacrifice_doom} doom. COoS gains an elder sign.")
        case $("CS", CoreExposure.name)                => spellbook(CoreExposure.name, s"Action: Cost ${CSValues.CoreExposure_cost}", "Summon a globule in a region with a cultist and a meteorite. The meteorite is eliminated. A gate is not required. Globules can now only be moved (for free) alongside a cultist. They cannot be moved by any other means, and do not participate in combat.")

        case _ => ""
    }

    // The Invasion (TI) — the Elder Sign values Baphomet has collected this Action
    // Phase, printed after his Combat line as "(2,2)". "(-)" when he has none, which
    // is the state at the start of every Action Phase and throughout the Doom Phase
    // (Game.tiElderSignValuesThisActionPhase is cleared at both). Read live from
    // Overlays.currentGame, same idiom as dsAvatarCombat/trbRiderFlipped.
    def tiElderSignBracket : String = Overlays.currentGame match {
        case Some(g) if g.tiElderSignValuesThisActionPhase.any => " (" + g.tiElderSignValuesThisActionPhase.mkString(",") + ")"
        case _                                                 => " (-)"
    }

    // Baphomet's Combat as TI.strength counts it: 4 plus the Doom earned from Elder Signs
    // this Action Phase. "4+" when no game with The Invasion is running.
    def tiBaphometCombat : String = Overlays.currentGame match {
        case Some(g) if g.factions.has(TI) => (4 + g.tiElderSignDoomThisActionPhase).toString
        case _                             => "4+"
    }

    // The Invasion (TI) — faction info card. All text VERBATIM from the Invasion
    // implementation guide §1.5–§1.10. Do not paraphrase.
    def tiFactionOverlay() = {
        faction(TI, "info:ti-background", EternalServitude, "Ongoing",
            "If you have 0 Power and Baphomet is in play and another player is still Active, then during your turn participate as if you had 2 Power. You cannot perform Rituals of Annihilation. This is not optional.",
            $(Scavenge, Eclipse, Infernolatreia, Hellgate, BloodOffering, EntropySiphon), $(
            (DemonLarvae, 6, "1", "0", s"""<div class=p>Abilities: ${reference(TI, Portend)}, ${reference(TI, Larvae)}</div>"""),
            (Gryllus,     6, "2", "1", s"""<div class=p>Spellbook: ${reference(TI, Scavenge)}</div>"""),
            (Fiend,       4, "4", "3", s"""<div class=p>Spellbook: ${reference(TI, EntropySiphon)}</div>"""),
            (Baphomet,    1, "0", tiBaphometCombat, s"""
                <div class=p>${cost("How to Awaken Baphomet:")}</div>
                <div class=p>${cost("1)")} Permanently remove your Faction Unit in an Area from the game.</div>
                <div class=p>${cost("2)")} Baphomet appears in that Area.</div>
                <div class=p>${combat} 4 plus the total Doom you have earned from Elder Signs this Action Phase.${tiElderSignBracket}</div>
                <div class=p>${reference(TI, UnquenchableThirst)}</div>
                <div class=p>${reference(TI, SacramentOfFlesh)}</div>
                <div class=p>${reference(TI, BaphometsFury)}</div>""")
        ), setup = true)
    }

    // The Invasion (TI) — Baphomet's Fury owner-aware two-sided card overlay
    // (§1.8/§2.12). Shows BOTH real card faces extracted from the implementation
    // guide docx: the inactive front (goat-skull side, "no effect until the Ritual
    // Track hits 7") and the active back (Torment + Transference rules). The live
    // side and current owner are read from Overlays.currentGame — before the Ritual
    // Track first reaches 7 the card is inactive (front up, owned by The Invasion);
    // once flipped it is active and can move to an enemy via Transference. The
    // face-up side is highlighted and the current owner named in their faction color.
    def tiFuryOverlay() : String = {
        val fury : (Boolean, Faction) = Overlays.currentGame match {
            case Some(g) if g.factions.has(TI) => (g.tiFuryFlipped, g.tiFuryOwnerF)
            case _                             => (false, TI)
        }
        val flipped = fury._1
        val owner   = fury._2
        val status =
            if (flipped) s"""<span style="font-size:160%;font-weight:bold;color:red;">Status: ACTIVE</span> (the Ritual Track has reached 7) — currently owned by ${owner.full}."""
            else         s"""<b>Status:</b> INACTIVE — flips permanently the first time the Ritual Track Marker reaches 7."""
        s"""
            <table class="spellbook-table" style="">
                <thead>
                    <tr>
                        <th style=width:20%>
                        </th>
                        <th style=width:60%>
                        </th>
                        <th style=width:20%>
                        </th>
                    </tr>
                </thead>
                <tbody>
                    <tr>
                        <td>
                        </td>
                        <td>
                            <div class="h1 black-border" style="margin-right:-3ex;margin-left:-3ex;"><span class="ability-color inline-block">${BaphometsFury.name}</span></div>
                            <div class="white-border">
                                <div class=p>${status}</div>
                                <div class=p><b>Torment (Ongoing):</b> When you would Kill or Eliminate enemy Unit(s) (except via Capture), the enemy instead loses Power for each Unit lost, equal to half the original cost of the Unit rounded up. If the enemy cannot pay the total Power loss, this has no effect. This is not optional.</div>
                                <div class=p><b>Transference (Ongoing):</b> When an enemy Faction Kills or Eliminates one of your Units (not via Capture), transfer ownership of Baphomet's Fury to that enemy at the end of the current Action. When it changes ownership, The Invasion gains 1 Doom. Not optional.</div>
                            </div>
                        </td>
                        <td>
                        </td>
                    </tr>
                    <tr>
                        <td>
                        </td>
                        <td>
                        </td>
                        <td>
                        </td>
                    </tr>
                </tbody>
            </table>"""
    }

    // The Invasion (TI) — overlay dispatch helper (extracted from the giant `info`
    // match so that method stays under the JVM 64KB method-size limit). Handles the
    // faction info card, the 6 spellbook-requirement panels, and the spellbook /
    // ability info cards. LAYER 1: text is live; the mechanics are layered in later.
    def tiOverlay(s : $[Any]) : String = s match {
        case $("TI") => tiFactionOverlay()

        case $("TI", "Setup") => rulesCard("Setup",
            "After Windwalker, start with 8 Power and place a Lord's Shadow, a Fiend and 6 Demon Larvae in any unoccupied Area (following any Map restrictions that would apply to Opener of the Way).",
            "Follow the Setup instructions on the Lord's Shadow Card.",
            "You can only Awaken Independent Great Old Ones if doing so would not have you Control more total Great Old Ones than Lord's Shadows.")

        case $("TI", "Portents") => rulesCard("Portents",
            "At the end of your setup (after you've chosen your Start location and before Opener of the Way has set up), in turn order, each non-Invasion Player (including Opener of the Way) places one Portent in any Area not containing a Gate or Portent, and also not adjacent to The Invasion's Start Area (max 5 Portents may be placed in this way).")

        // The key has no apostrophe: one would end the string in the card's onclick attribute.
        case $("TI", "Lords Shadows") => rulesCard("Lord's Shadows",
            "Lord's Shadows are identical to Gates for all purposes except the following:",
            "1) Lord's Shadows cannot be moved.",
            "2) Gates may be built in Areas with Lord's Shadows (however, they still may not be moved there by abilities like <i>The Beyond One</i>, as that ability specifies that the Gate moved can't be moved to another Area with a Gate).",
            "3) Lord's Shadows are Controlled by The Invasion player by default (without a Controlling Unit) unless there is a Controlled Gate in the same Area, in which case that player Controls the Shadow as an additional Gate. Yog-Sothoth counts as a Gate for this purpose if he's the only non-Shadow Gate in the Area.",
            "If an Invasion-Controlled Lord's Shadow is destroyed (e.g. Ithaqua, the Bhole, etc.), The Invasion gains 2 Elder Signs instead of any other reward or effect.",
            "If an Area with Portents is destroyed (e.g. Shaggai), The Invasion gains 1 Elder Sign.")

        // Spellbook requirements (guide §1.9) — the six brown boxes.
        case $("TI", TIAwakenBaphomet.text)      => requirement("Awaken Baphomet.")
        case $("TI", TISecondDoomPhase.text)     => requirement("At the end of the second Doom Phase, take this Spellbook. All other players lose 1 Doom.")
        case $("TI", TIPayPowerDoom.text)        => requirement("Pay 4 Power and 1 Doom as your Action.")
        case $("TI", TICapturedTwoFactions.text) => requirement("Have Captured Cultists on your Faction Sheet from 2 or more Factions.")
        case $("TI", TICreateShadow1.text)       => requirement("Create a Lord's Shadow.")
        case $("TI", TICreateShadow2.text)       => requirement("Create another Lord's Shadow.")

        // Faction abilities (guide §1.5, §1.7, §1.8).
        case $("TI", EternalServitude.name)   => spellbook(EternalServitude.name, "Ongoing (Faction Ability)", "If you have 0 Power and Baphomet is in play and another player is still Active, then during your turn participate as if you had 2 Power. You cannot perform Rituals of Annihilation. This is not optional.")
        case $("TI", Portend.name)            => spellbook(Portend.name, "Demon Larvae Action, Cost X", "In an Area containing Demon Larvae and a Portent, add another Portent. If there are 4 Portents in the Area, remove them and put a Lord's Shadow and a Fiend in the Area. Cost equals the number of Portents already in the Area plus one (2, 3 or 4), OR 0 if the number of your Larvae in the Area is equal to or greater than the number of Portents already in the Area plus one.")
        case $("TI", Larvae.name)             => spellbook(Larvae.name, "Demon Larvae Ongoing", "Your Larvae cannot Build or Control Gates but count as Acolytes for all other purposes. This is not optional.")
        case $("TI", UnquenchableThirst.name) => spellbook(UnquenchableThirst.name, "Baphomet Ongoing", "Pay 1 Doom (instead of Power) to Attack or Capture in Baphomet's Area. This is not optional and cannot be disabled or removed by other effects.")
        case $("TI", SacramentOfFlesh.name)   => spellbook(SacramentOfFlesh.name, "Baphomet, Doom Phase", "If Baphomet is in play, you must: (1) Permanently remove a Faction Unit you Control from the game (or 2 Units if you have all 6 Spellbooks). Spare 1 Unit for each Cultist that was on your Faction Card during Gather Power. (2) Gain 1 Elder Sign (or 2 if you have all 6 Spellbooks).")
        case $("TI", BaphometsFury.name)      => tiFuryOverlay()

        // Library spellbooks (guide §1.10).
        case $("TI", Scavenge.name)       => spellbook(Scavenge.name, "Action: Cost 2", "Move any number of your Gryllusses. Then, as part of the same Action, all of your Gryllusses may either Battle in their Area(s) for free or Capture in their Area(s) by paying 1 Power each (but not more than one Battle or Capture per Area). Only your Gryllusses participate on your side of any Battles.")
        case $("TI", Eclipse.name)        => spellbook(Eclipse.name, "Only Once", "Play this at any time prior to the Doom Phase. All other Factions (except Sleeper, if copying Eternal Servitude) do not gain Doom for Unit-Controlled Gates this Doom Phase. They may still earn Doom from Rituals and other effects, if able. Flip this Spellbook face down after use to indicate it cannot be used again.")
        case $("TI", Infernolatreia.name) => spellbook(Infernolatreia.name, "Ongoing", "If you would gain 1 or more Elder Signs, you may instead first draw and look at Elder Signs equal to the number of your Lord's Shadows plus one. Keep the gained amount and return the rest (if any).")
        case $("TI", Hellgate.name)       => spellbook(Hellgate.name, "Action: Cost 2", "Relocate any number of your Units from a single Area with a Lord's Shadow to another single Area with a Lord's Shadow.")
        case $("TI", BloodOffering.name)  => spellbook(BloodOffering.name, "Action: Cost 0", "Draw and reveal 4 Elder Signs. Enemies have 2 minutes to offer you a Cultist from play in exchange for the Doom from a single revealed Elder Sign. If any enemy makes an offer, you must accept one of them (no declining) and Capture that Cultist; that player gains Doom for that Elder Sign, which is discarded. Return all remaining Elder Signs to the pool. Flip this face down until the Gather Power Phase.")
        case $("TI", EntropySiphon.name)  => spellbook(EntropySiphon.name, "Ongoing", "Fiends can Control Gates. At the end of the Doom Phase, enemies must collectively decide how to lose 4 Power for each Fiend-Controlled Gate. For every 4 Power not lost this way, all players with more Doom than you lose 1 Doom.")

        case _ => ""
    }

    // Faceless Blight (FBE) — overlay dispatch helper (extracted from the giant
    // `info` match so that method stays under the JVM 64KB limit). Handles the
    // faction info card, the 6 spellbook-requirement panels, and the 7 spellbook /
    // ability info cards (verbatim from card art, §1.9 / §1.10).
    def fbeOverlay(s : $[Any]) : String = s match {
        case $("FBE") => fbeFactionOverlay()

        // Task 3.11.9 / §4.0.7 — Faction-Card dice-pool detail overlay (custom,
        // Cursed-Tomes dynamic pattern). Opened by clicking the HUD dice strip
        // (Task 3.11.1). Renders each card die by face icon (Kill crimson / Pain
        // orange / Miss dim grey) plus the live Byagoona-combat subtotal = count of
        // Kill+Pain faces (pip >= 4). State is populated from displayGame each tick
        // into FBEFactionCardOverlay (CthulhuWarsSolo.scala). Shows "0" once any
        // dice source is acquired; an empty list still renders the panel with a
        // "(no dice)" note (the strip itself hides when empty, per §4.0.7).
        case $("FBE", "FactionCard") => fbeFactionCardOverlay()

        // Task 3.11.6 / §4.0.4 — Byagoona awaken-selector "?" detail overlay.
        // Opened from the clickable "?" on Byagoona's faction-card GOO slot while he
        // is OFF the map and FBE controls >= 1 Monster. Explains the self-sacrifice
        // Awaken procedure and the live Power-cost preview "max(0, 10 - SCost)". The
        // actual Awaken is performed through FBE's MainAction menu
        // (ByagoonaAwakenMainAction); this is the informational overlay only.
        case $("FBE", "ByagoonaAwaken") => fbeByagoonaAwakenOverlay()

        case $("FBE", "Setup") => requirement("After Progenitus, 8 Power, 6 Acolytes and a Controlled Gate in an Area not adjacent to another faction's Start Area.")

        case $("FBE", ChangelingAdherentsReq.text) => requirement("3+ Kills are Rolled in Any Battle.")
        // NecromanticSporesReq and AnimatedRushReq share identical v16 text, so a
        // single case covers both (see FungalThrallDiceMainAction in FactionFBE.scala).
        case $("FBE", NecromanticSporesReq.text)   =>
            val locationInfo = currentGame match {
                case Some(g) =>
                    implicit val gg : Game = g
                    val thralls = FBE.onMap(FungalThrall)
                    if (thralls.any)
                        "<br/><br/><span class=cost-color>Fungal Thralls on map (" + thralls.num + "):</span> " +
                        thralls./(t => t.region.toString).distinct./(r => r + " (" + thralls.count(_.region.toString == r) + ")").mkString(", ")
                    else
                        "<br/><br/><span class=cost-color>No Fungal Thralls on map.</span>"
                case None => ""
            }
            requirement("As an Action, Eliminate a Fungal Thrall and Discard a die from your Faction Card. " +
                "Eliminating 2 Thralls and Discarding 2 Dice in one Action satisfies both this and the Animated Rush requirement." + locationInfo)
        case $("FBE", ShapestealingReq.text)        => requirement("Have 3 Units in an Enemy Start Area.")
        case $("FBE", SuccorReq.text)               => requirement("Byagoona is Slain.")
        case $("FBE", OverlordOfDeathReq.text)      => requirement("Awaken Byagoona.")

        case $("FBE", FeastUponDeath.name)       => spellbook(FeastUponDeath.name,       "Ongoing (Faction Ability)", "Whenever one or more Units are Eliminated by a means other than Capture in an Area with your Units, gain 1 Power.")
        case $("FBE", ChangelingAdherents.name)  => spellbook(ChangelingAdherents.name,  "Move", "When Byagoona Moves, Discard any number of Dice from your Faction Card to move exactly twice that many other Units for free.")
        case $("FBE", NecromanticSpores.name)    => spellbook(NecromanticSpores.name,    s"Action: Cost ${FBEValues.FacelessOnes_cost}", "Choose an Area with your Acolyte and an Enemy Acolyte Controlling a Gate. Your opponent must retreat that Acolyte to an adjacent Area unless they Eliminate another Unit Present.")
        case $("FBE", Shapestealing.name)        => spellbook(Shapestealing.name,        "Pre-Battle", "Choose an enemy Unit Type Present. If a Unit of that Type is Killed, place a Fungal Thrall in the Area Post-Battle.")
        case $("FBE", AnimatedRush.name)         => spellbook(AnimatedRush.name,         "Post-Battle", "If an Enemy Unit was Killed, Eliminate a Monster you Own which remained in the Battle Area to create a Fungal Thrall for each enemy Unit Killed.")
        case $("FBE", Succor.name)               => spellbook(Succor.name,               "Ongoing", "Whenever you Summon a Monster or Recruit a Cultist, Discard Dice from your Faction Card equal to its Cost to repeat the Action for free in the same Area.")
        case $("FBE", OverlordOfDeath.name)      => spellbook(OverlordOfDeath.name,      "Doom Phase", "Eliminate any number of your Units to choose 1, then roll that many dice:<br>" +
            "• Gain an Elder Sign if their total value exceeds that of the Ritual Marker.<br>" +
            "• Place those dice on your Faction Card.")

        case _ => ""
    }

    // Faceless Blight (FBE) — Faction-Card dice-pool detail overlay (Task 3.11.9 / §4.0.7).
    // Renders the dice currently on the FBE Faction Card (FBEFactionCardOverlay.dice — pip
    // values 1-6) as a row of face icons and reports Byagoona's live combat-dice subtotal
    // (count of Kill+Pain faces, pip >= 4). Faces per FBEExpansion.face: 6 = Kill (crimson),
    // 4-5 = Pain (orange), 1-3 = Miss (dim grey). Styled per the §4.0 KEY on the shared
    // spellbook parchment background.
    def fbeFactionCardOverlay() = {
        val dice = FBEFactionCardOverlay.dice
        // Per-die face cell: large pip value coloured by face class, with a face label.
        val cells = dice.sortBy(x => x)./{ pip =>
            val (cls, label) =
                if (pip >= 6) ("str", "Kill")
                else if (pip >= 4) ("pain", "Pain")
                else ("halfhigh", "Miss")   // Miss = dim grey per §4.0.7 / §4 KEY
            s"""<td style="padding:6px 14px;text-align:center;vertical-align:middle;">
                    <div class="$cls" style="font-size:200%;font-weight:bold;line-height:1;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">${pip}</div>
                    <div class="$cls" style="font-size:80%;">${label}</div>
                </td>"""
        }.mkString("")
        val combat = dice.count(_ >= 4)
        val diceRow =
            if (dice.any) s"""<tr>$cells</tr>"""
            else s"""<tr><td style="padding:8px 14px;color:#bbbbbb;font-style:italic;">(no dice on Faction Card)</td></tr>"""
        val header =
            s"""<tr><td colspan="${math.max(1, dice.num)}" style="padding:6px 14px;border-bottom:1px solid grey;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">""" +
            s"""<span class="ability-color">Faceless Blight</span> <span class="cost-color">Faction Card</span></td></tr>"""
        val footer =
            s"""<tr><td colspan="${math.max(1, dice.num)}" style="padding:8px 14px;border-top:1px solid grey;font-size:90%;text-shadow:1px 1px 2px rgba(0,0,0,0.85);">""" +
            s"""<span class="ability-color">${Byagoona.name}</span> combat = <span class="str">${combat}</span> """ +
            s"""<span class="nt">(Kill + Pain faces)</span></td></tr>"""
        s"""<table class="spellbook-table"><tbody>$header$diceRow$footer</tbody></table>"""
    }

    // Faceless Blight (FBE) — Byagoona awaken-selector "?" detail overlay (Task 3.11.6 / §4.0.4).
    // Informational panel for the clickable "?" on Byagoona's GOO card slot: it explains the
    // self-sacrifice Awaken procedure (§1.8) and shows the live Power-cost preview. The actual
    // Awaken is offered through FBE's MainAction menu (ByagoonaAwakenMainAction).
    def fbeByagoonaAwakenOverlay() = {
        spellbook("Awaken " + Byagoona.name, "Action",
            s"""<div class=p>${cost("How to Awaken " + Byagoona.name + ":")}</div>
                <div class=p>${cost("1)")} Eliminate one or more of your Monsters in a single Area, then roll dice equal to their total Cost.</div>
                <div class=p>${cost("2)")} Set all of those dice on your Faction Card.</div>
                <div class=p>${cost("3)")} Pay Power equal to <span class=cost-color>max(0, ${FBEValues.Byagoona_awakenCost} - the number of Monsters Eliminated)</span>.</div>
                <div class=p>${cost("4)")} ${Byagoona.name} appears in the Area.</div>
                <div class=p>${combat} Equal to the number of Results (Kills and Pains) on dice on your Faction Card.</div>""")
    }

    // Faceless Blight (FBE) — Homebrew faction info card (§G14). Unique ability:
    // Feast Upon Death (Ongoing, v16, was Self Consuming). Byagoona awakens via a
    // Monster-sacrifice procedure; his Combat = the count of Kill/Pain faces on the
    // Faction-Card dice pool.
    def fbeFactionOverlay() = {
        def fbeRef(sb : Spellbook) =
            s"""<span class="ability-color pointer" onclick="onExternalClick('FBE', '${sb.name}')">${sb.name}</span>"""
        faction(FBE, "info:fbe-background", FeastUponDeath, "Ongoing",
            "Whenever one or more Units are Eliminated by a means other than Capture in an Area with your Units, gain 1 Power.",
            // Unit-less spellbooks only (designer bug r_ZpQh41Q1): Dimorphic Gestation (Succor id)
            // and Succor (OverlordOfDeath id). The other four are listed on their unit rows below.
            // NB: Scala identifiers != display names (see SPELLBOOKS note in FactionFBE.scala).
            $(Succor, OverlordOfDeath), $(
            (Acolyte,      FBEValues.Acolyte_count, "1", "0", s"""<div class=p>Setup: 6 Acolytes + a Controlled Gate in an empty area not adjacent to another faction's start area. Spellbook: ${fbeRef(NecromanticSpores)}</div>"""),
            (FungalThrall, FBEValues.FungalThrall_count, "" + FBEValues.FungalThrall_cost, "" + FBEValues.FungalThrall_combat, s"""<div class=p>Spellbooks: ${fbeRef(Shapestealing)}, ${fbeRef(AnimatedRush)}</div>"""),
            (Byagoona,     FBEValues.Byagoona_count, "?", calc(g => g.fbeCardDice.count(_ >= 4)), s"""
                <div class=p>${cost(s"How to Awaken ${Byagoona.name}:")}</div>
                <div class=p>${cost("1)")} Eliminate one or more of your Monsters in a single area, then roll dice equal to their total Cost.</div>
                <div class=p>${cost("2)")} Set all of those dice on your Faction Card.</div>
                <div class=p>${cost("3)")} Pay Power equal to ${FBEValues.Byagoona_awakenCost} minus the number of Monsters Eliminated (floored at 0).</div>
                <div class=p>${cost("4)")} Byagoona appears in the Area.</div>
                <div class=p>${combat} Equal to the number of Results (Kills and Pains) on dice on your Faction Card.</div>
                <div class=p>${cost("Overlord of Death (Post-Battle):")} Before results are Assigned, swap any number of your results with those on your Faction Card.</div>
                <div class=p>Spellbook: ${fbeRef(ChangelingAdherents)}</div>""")
        ), setup = true)
    }

    // Permeation (PRM) — overlay dispatch helper
    def prmOverlay(s : $[Any]) : String = s match {
        case $("PRM") => prmFactionOverlay()

        case $("PRM", "Setup") => requirement(s"After Windwalker and Before Anubi, 8 Power, ${PRMValues.Acolyte_count} Acolytes and a Controlled Gate in an empty Sea Area.")

        case $("PRM", Control2LandGatesReq.text)     => requirement(s"Control ${PRMValues.Control2LandGatesReq_gates} Gates in Land Areas.")
        case $("PRM", Pay2DoomFlipSpellbookReq.text) => requirement(s"As an Action, Pay ${PRMValues.Pay2DoomFlipSpellbookReq_doom} Doom and Flip one of your Face Up Spellbooks Face Down until the Doom Phase.")
        case $("PRM", NoFledglingsInPoolReq.text)    => requirement("Have no Celestial Fledglings in your Pool.")
        case $("PRM", EnemyHas3SpellbooksReq.text)   => requirement(s"Another Faction has ${PRMValues.EnemyHas3SpellbooksReq_spellbooks} or more Spellbooks on its Faction Card.")
        case $("PRM", YcgnaAttackerInBattleReq.text) => requirement("Ycgn'àgnnisssz is an Attacker in a Battle.")
        case $("PRM", AwakenYcgnaReq.text)           => requirement("Awaken Ycgn'àgnnisssz.")

        case $("PRM", MakeAsOne.name)     => spellbook(MakeAsOne.name,     "Ongoing (Faction Ability)", s"Other Factions may activate your Spellbook Abilities by Paying you their Power Costs. You gain ${PRMValues.MakeAsOne_doomPerFlip} Doom whenever this causes your Spellbook to become Flipped.")
        case $("PRM", AtomicUnity.name)   => spellbook(AtomicUnity.name,   s"Action: Cost ${PRMValues.AtomicUnity_cost}", s"Eliminate a Monster you control to gain Power equal to its Cost minus one. Flip this Spellbook Face Down until the Doom Phase if you gained ${PRMValues.AtomicUnity_flipPower} or more Power this way.")
        case $("PRM", EldritchLove.name)  => spellbook(EldritchLove.name,  s"Action: Cost ${PRMValues.EldritchLove_cost}", s"Gain ${PRMValues.EldritchLove_elderSigns} Elder Sign${(PRMValues.EldritchLove_elderSigns != 1).??("s")} if you have ${PRMValues.EldritchLove_faceDownNeeded} or more Face Down Spellbooks. Flip this Spellbook Face Down until the Doom Phase.")
        case $("PRM", Osmosis.name)       => spellbook(Osmosis.name,       s"Action: Cost ${PRMValues.Osmosis_cost}", "Choose two adjacent Areas. Each faction with units in at least one of those Areas, beginning with you and proceeding in turn order, evenly distributes their Units present between those Areas.")
        case $("PRM", Protogenesis.name)  => spellbook(Protogenesis.name,  s"Action: Cost ${PRMValues.Protogenesis_cost}", "Place the lowest cost Monster from your Pool into any Area already containing your Units. Flip this Spellbook Face Down until the Doom Phase if you have no Monsters remain in your Pool.")
        case $("PRM", SpeakReality.name)  => spellbook(SpeakReality.name,  "Action: Cost X", "Choose a Faction with Units in Ycgn'àgnnisssz's Area and name a Common Action (Move, Summon, Battle, Capture, Build Gate, or Recruit). They can take no other Action on their next turn if they are able to perform the named Action spending at least as much Power as you spent. If you spend less than the required Cost, nothing happens.")
        case $("PRM", ZealousSpark.name)  => spellbook(ZealousSpark.name,  s"Unlimited Action: Cost ${PRMValues.ZealousSpark_doomCost} Doom", "Move ANY Monster from its Area to an Adjacent Area.")

        case _ => ""
    }

    def prmFactionOverlay() = {
        def prmRef(sb : Spellbook) = s"""<span class="ability-color pointer" onclick="onExternalClick('PRM', '${sb.name}')">${sb.name}</span>"""
        def combat = """<span class="combat-color">Combat</span>"""
        def cost(s : String) = s"""<span class="cost-color">$s</span>"""
        def ref(sb : Spellbook) = s"""<span class="ability-color">${sb.name}</span>"""
        faction(PRM, "info:prm-background", MakeAsOne, "Ongoing", s"Other Factions may activate your Spellbook Abilities by Paying you their Power Costs. You gain ${PRMValues.MakeAsOne_doomPerFlip} Doom whenever this causes your Spellbook to become Flipped.",
            $(AtomicUnity, EldritchLove, Osmosis, Protogenesis, SpeakReality, ZealousSpark), $(
            (Acolyte,           PRMValues.Acolyte_count, "1", "0", s"""<div class=p>Setup: ${PRMValues.Acolyte_count} Acolytes + a Controlled Gate in an empty Sea Area.</div>"""),
            (AstralEgg,         PRMValues.AstralEgg_count, "" + PRMValues.AstralEgg_cost, "" + PRMValues.AstralEgg_combat, s"""<div class=p>Replace with ${Ycgnagnnisssz.name} when Awakening.</div>"""),
            (CelestialFledgling, PRMValues.CelestialFledgling_count, "1+", "1+", s"""<div class=p>${cost("Cost")} and ${combat} equal to the number of Fledglings in play plus one.</div><div class=p>Spellbook: ${prmRef(Protogenesis)}</div>"""),
            (Ycgnagnnisssz,     PRMValues.Ycgnagnnisssz_count, "?", "?", s"""
                <div class=p>${cost(s"How to Awaken ${Ycgnagnnisssz.name}:")}</div>
                <div class=p>${cost("1)")} Have an Astral Egg in play.</div>
                <div class=p>${cost("2)")} Pay ${PRMValues.Ycgnagnnisssz_awakenCost} Power.</div>
                <div class=p>${cost("3)")} Replace the Egg with ${Ycgnagnnisssz.name}.</div>
                <div class=p>${combat} Equal to your number of Earned Spellbooks plus the total number of Face Down Spellbooks on all Faction Cards.</div>
                <div class=p>Mother's Aid ${cost("(Ongoing):")} On their turn, any opponent may pay you ${PRMValues.MothersAid_power} Power to control ${Ycgnagnnisssz.name} this turn. Moving her costs 0 Power for them.</div>
                <div class=p>Fathomless Progenitor ${cost("(Ongoing):")} While controlled by another player, ${Ycgnagnnisssz.name} cannot be assigned Combat results or Eliminated. She can only be moved by the Move Action. If that player battles you in her Area, she does not take part: she adds no Combat and cannot receive results. This ability is not optional.</div>
                <div class=p>Spellbook: ${prmRef(SpeakReality)}</div>""")
        ), setup = true)
    }

    // Sphinx Worshippers (SW) — overlay dispatch helper (same idiom as prmOverlay above).
    def swOverlay(s : $[Any]) : String = s match {
        case $("SW") => swFactionOverlay()

        case $("SW", "Setup") => requirement(s"After Ancients, place ${SWValues.Setup_Acolyte} Acolytes and a Controlled Gate, in a land Area.")

        case $("SW", KidnapReq.text)        => requirement("Use Kidnap (your Unique Faction Ability).")
        case $("SW", BottomlessPitReq.text) => requirement("Perform Bottomless Pit.")
        case $("SW", HungerReq2.text)       => requirement(s"The Hunger Track reaches ${SWValues.HungerReq2_threshold}.")
        case $("SW", HungerReq4.text)       => requirement(s"The Hunger Track reaches ${SWValues.HungerReq4_threshold}.")
        case $("SW", NitokrisReq.text)      => requirement(s"${QueenNitokris.name} is Killed or Eliminated.")
        case $("SW", AwakenSphinxReq.text)  => requirement(s"Awaken ${BlackSphinx.name}.")

        case $("SW", FuneralProcession.name) => spellbook(FuneralProcession.name, "Ongoing", s"${HybridMummy.plural} move for free with ${QueenNitokris.name}.")
        case $("SW", BottomlessPit.name)     => spellbook(BottomlessPit.name, s"Action: Cost ${SWValues.BottomlessPit_cost}", s"Any Faction may use this ability so long as the Hunger Track is not at 0. In ${BlackSphinx.name}'s Area, Eliminate a Monster you don't own to gain Elder Signs equal to its printed Cost minus ${SWValues.BottomlessPit_costMinus}, and reduce the Hunger Track by the same amount. ${SW.name} gains ${SWValues.BottomlessPit_swBonusPower} Power and ${SWValues.BottomlessPit_swBonusES} Elder Sign when an opponent uses this ability.")
        case $("SW", AncientEmetic.name)     => spellbook(AncientEmetic.name, "Action", s"Advance the Hunger Track by ${SWValues.Hunger_ancientEmeticGain}. Summon a Monster or Terror from your pool, into an Area with your Controlled Gate, for ${SWValues.AncientEmetic_costDiscount} Power less than its printed Cost (minimum 0).")
        case $("SW", ConvertTheFaithless.name) => spellbook(ConvertTheFaithless.name, "Post-Battle", s"""In a Battle with ${PharoahKephren.name}:
            <div class=p>- replace one killed or eliminated enemy Cultist with a ${HybridMummy.name}, Or</div>
            <div class=p>- Convert one killed or eliminated enemy Monster to your mummified Monster.</div>
            <div class=p>Mummified Monsters move for free with ${PharoahKephren.name}, have one less Combat than they did originally, and are returned to their pool during the Gather Power phase.</div>""")
        // Legacy pre-v75 spellbook — only reachable from old saved games/replays.
        case $("SW", MonstrousForepaw.name)  => spellbook(MonstrousForepaw.name, "Ongoing", s"${BottomlessPit.name} may be performed in Areas adjacent to ${BlackSphinx.name}.")
        case $("SW", Starvation.name)        => spellbook(Starvation.name, "Doom Phase", s"Rituals of Annihilation may be discounted by the current value of the Hunger Track. If you do: divide the current value of the Hunger Track by ${SWValues.Starvation_esDivisor} (rounded down) and take that many Elder Signs, then advance the Hunger Track by ${SWValues.Hunger_discountedRitualGain}.")
        case $("SW", MummiesCurse.name)      =>
            spellbook("Life from Death", "Pre-Battle",
                s"Replace a ${HybridMummy.name} with ${SWValues.LifeFromDeath_cultists} ${Acolyte.plural} from your pool, and ${MummiesCurse.name} may not be used this Battle.") +
            spellbook(MummiesCurse.name, "Post-Battle",
                s"""Eliminate a Pained ${HybridMummy.name} to add ${SWValues.MummiesCurse_pains} Pains to your Battle results.
                    <div class=p>This is one Spellbook with two powers — use one or the other in a given Battle, not both. A Moonbeast blocks both sides.</div>""")

        case _ => ""
    }

    def swFactionOverlay() = {
        def swRefAs(sb : Spellbook, label : String) = s"""<span class="ability-color pointer" onclick="onExternalClick('SW', '${sb.name}')">$label</span>"""
        def swRef(sb : Spellbook) = swRefAs(sb, sb.name)
        def combat = """<span class="combat-color">Combat</span>"""
        def cost(s : String) = s"""<span class="cost-color">$s</span>"""
        def calcText(f : Game => String) : String = Overlays.currentGame match {
            case Some(g) => f(g)
            case None    => "?"
        }
        faction(SW, "info:sw-background", Kidnap, "Post-Battle",
            s"The enemy chooses one of their pained or killed Monsters. Its pain/ kill is cancelled. While it shares a region with ${QueenNitokris.name}, it lays sideways, is controlled by ${SW.name}, is exempted from Battle (including abilities), is moved for free with ${QueenNitokris.name} including pains, and cannot be moved by any other means.",
            $(BottomlessPit, AncientEmetic, Starvation), $(
            (Acolyte,       SWValues.Acolyte_count, "1", "0", ""),
            (HybridMummy,   SWValues.HybridMummy_count, "" + SWValues.HybridMummy_cost, "" + SWValues.HybridMummy_combat, s"""<div class=p>Spellbooks: ${swRef(FuneralProcession)}, ${swRef(AncientEmetic)}, ${swRefAs(MummiesCurse, "Life/ Curse")}, ${swRef(ConvertTheFaithless)}</div>"""),
            (PharoahKephren, SWValues.PharoahKephren_count, "" + SWValues.PharoahKephren_cost, "" + SWValues.PharoahKephren_combat, s"""<div class=p>Spellbooks: ${swRef(AncientEmetic)}, ${swRef(ConvertTheFaithless)}</div>"""),
            (QueenNitokris, SWValues.QueenNitokris_count, "" + SWValues.QueenNitokris_cost, calc(g => { implicit val gg : Game = g; SWValues.QueenNitokris_combatBase + g.swHunger }), s"""
                <div class=p>${combat} Rolls dice equal to ${SWValues.QueenNitokris_combatBase} plus the current Hunger Track value, and adds Pains equal to the current Hunger Track value.</div>
                <div class=p>Spellbooks: ${swRef(FuneralProcession)}, ${swRef(AncientEmetic)}, ${swRef(BottomlessPit)}</div>"""),
            (BlackSphinx,   SWValues.BlackSphinx_count, calc(g => math.max(0, SWValues.BlackSphinx_awakenBaseCost - g.swHunger)), calcText(g => s"${SWValues.BlackSphinx_kills} Kill + ${g.swHunger * SWValues.BlackSphinx_painsPerHunger} Pains"), s"""
                <div class=p>${cost(s"How to Awaken ${BlackSphinx.name}:")}</div>
                <div class=p>${cost("1)")} Pay ${SWValues.BlackSphinx_awakenBaseCost} Power minus the current Hunger Track value.</div>
                <div class=p>${cost("2)")} ${BlackSphinx.name} appears in the Area with your Controlled Gate. ${BlackSphinx.name} cannot be moved by any means.</div>
                <div class=p>${combat} Adds ${SWValues.BlackSphinx_kills} Kill plus Pains equal to the current Hunger Track value (no dice).</div>
                <div class=p><b>Ceaseless Hunger (Ongoing):</b> Whenever ${BlackSphinx.name} is Awakened or assigned a pain, advance the Hunger Track by ${SWValues.Hunger_awakenGain}. When he is Killed or Eliminated, advance it by ${SWValues.Hunger_killedGain} instead. Lose Doom and/or sacrifice Cultists equal to his Hunger in the Doom Phase. An enemy-controlled Elder Thing sharing his Area fully blocks this ability.</div>
                <div class=p>Spellbooks: ${swRef(ConvertTheFaithless)}, ${swRef(BottomlessPit)}</div>""")
        ), setup = true)
    }

    // Tribulation v16 (TRB) — overlay dispatch helper (same idiom as swOverlay/prmOverlay
    // above). NOT the DGT faction — see FactionTRB.scala header note.
    //
    // Flip state (White/Red/Black/Pale Rider keep one card slot each; the popup shows the
    // face-up side) is read live from Overlays.currentGame, same idiom as dsAvatarCombat.
    def trbRiderFlipped(sb : Spellbook) : Boolean = Overlays.currentGame match {
        case Some(g) if g.factions.has(TRB) => g.trbFlipped.contains(sb)
        case _ => false
    }

    def trbFlippedNote(sb : Spellbook) = s"""<div class=p><i>Back side of ${sb.name} (flipped).</i></div>"""
    def trbBackNote(back : String) = s"""<div class=p><i>Back side: ${back}.</i></div>"""

    def trbOverlay(s : $[Any]) : String = s match {
        case $("TRB") => trbFactionOverlay()

        case $("TRB", "Setup") => requirement("Before The Ancients; 8 Power, " + TRBValues.Acolyte_count + " Acolytes, and a controlled Gate in any empty Area without map Glyph.")

        case $("TRB", TRBWhiteRiderReq.text)  => requirement(TRBWhiteRiderReq.text)
        case $("TRB", TRBRedRiderReq.text)    => requirement(TRBRedRiderReq.text)
        case $("TRB", TRBBlackRiderReq.text)  => requirement(TRBBlackRiderReq.text)
        case $("TRB", TRBPaleRiderReq.text)   => requirement(TRBPaleRiderReq.text)
        case $("TRB", TRBMartyrsAltarReq.text)  => requirement(TRBMartyrsAltarReq.text)
        case $("TRB", TRBCosmicChaosReq.text) => requirement(TRBCosmicChaosReq.text)

        // Each two-sided Rider: face up = front side (ongoing effect + trigger-and-flip
        // clause, with a note naming the back side); once flipped, the popup shows the
        // back side's own name and rule (design v10 textB). Card slot keeps the Rider name.
        case $("TRB", TRBWhiteRider.name) =>
            if (trbRiderFlipped(TRBWhiteRider))
                spellbook("God's Plague", "Action: Cost " + TRBValues.GodsPlague_cost,
                    "All enemy Factions with one or more Units in Pestilence's Area choose one of their Units to receive a Pain. You choose the Area where each Unit retreats to, treating Tribulation as the opposing Faction. Ignore Battle abilities." + trbFlippedNote(TRBWhiteRider))
            else
                spellbook(TRBWhiteRider.name, "Ongoing", s"Enemy Units in Pestilence's Area cannot Move out and cannot Retreat from that Area.<br/><br/>During Post-Battle, if Pestilence is present and ${TRBValues.WhiteRider_painsToFlip} or more Pains are assigned to enemy Units, Gain ${TRBValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook." + trbBackNote("God's Plague"))

        case $("TRB", TRBRedRider.name) =>
            if (trbRiderFlipped(TRBRedRider))
                spellbook("God's Sword", "Ongoing", s"War now has ${TRBValues.War_combatGodsSword} Combat." + trbFlippedNote(TRBRedRider))
            else
                spellbook(TRBRedRider.name, "Ongoing", s"War now has ${TRBValues.War_combatRedRider} Combat.<br/><br/>During Battle, if War is present and you roll ${TRBValues.RedRider_diceToFlip} or more Combat dice, Gain ${TRBValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook." + trbBackNote("God's Sword"))

        case $("TRB", TRBBlackRider.name) =>
            if (trbRiderFlipped(TRBBlackRider))
                spellbook("God's Scales", "Ongoing", s"If Famine is in play, Gain ${TRBValues.GodsScales_power} Power when an enemy player performs the Capture a Cultist Action." + trbFlippedNote(TRBBlackRider))
            else
                spellbook(TRBBlackRider.name, "Ongoing", s"Famine counts as a Great Old One for Capture purposes.<br/><br/>During Gather Power Phase, if you Sacrifice one enemy Cultist, Gain ${TRBValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook." + trbBackNote("God's Scales"))

        case $("TRB", TRBPaleRider.name) =>
            if (trbRiderFlipped(TRBPaleRider))
                spellbook("God's Hand", "Post-Battle", "Your Units cannot be assigned Kills and eliminations in Death's Area." + trbFlippedNote(TRBPaleRider))
            else
                spellbook(TRBPaleRider.name, "Post-Battle", s"If Death is present, add ${TRBValues.PaleRider_kills} Kill to your results.<br/><br/>During Post-Battle, if Death is present and a Kill is assigned to a ${TRBValues.PaleRider_minCostToFlip}-cost or higher enemy Unit, Gain ${TRBValues.RiderFlip_elderSigns} Elder Sign and flip this Spellbook." + trbBackNote("God's Hand"))

        case $("TRB", TRBMartyrsAltar.name) =>
            spellbook(TRBMartyrsAltar.name, "Ongoing",
                "For each Unit in your pool, pay one less Power for Tribulation's Ritual of Annihilation.<br/><br/>" +
                s"If Pestilence, War, Famine and Death are in play when you perform a Ritual of Annihilation, Gain ${TRBValues.MartyrsAltar_elderSigns} Elder Sign.")

        case $("TRB", TRBCosmicChaos.name) =>
            spellbook(TRBCosmicChaos.name, "Ongoing", "Move any number of Conquests for free when you perform a Move Action during which you spend 1 or more Power.")

        case $("TRB", TRBDominion.name) =>
            spellbook(TRBDominion.name, "Ongoing", "When Performing the Move Action, Areas with Units you control are adjacent to each other.")

        case _ => ""
    }

    def trbFactionOverlay() = {
        def trbRef(sb : Spellbook) = s"""<span class="ability-color pointer" onclick="onExternalClick('TRB', '${sb.name}')">${sb.name}</span>"""
        faction(TRB, "info:trb-background", TRBDominion, "Action: Ongoing",
            "When Performing the Move Action, Areas with Units you control are adjacent to each other.",
            $(TRBWhiteRider, TRBRedRider, TRBBlackRider, TRBPaleRider, TRBMartyrsAltar, TRBCosmicChaos), $(
            (Acolyte,        TRBValues.Acolyte_count, "1", "0", ""),
            (TRBConquest,    TRBValues.Conquest_count, "" + TRBValues.Conquest_cost, "" + TRBValues.Conquest_combat, s"""<div class=p>Spellbook: ${trbRef(TRBCosmicChaos)}</div>"""),
            (TRBPestilence,  TRBValues.Pestilence_count, "" + TRBValues.Pestilence_cost, "" + TRBValues.Pestilence_combat, s"""<div class=p>Spellbook: ${trbRef(TRBWhiteRider)}</div>"""),
            (TRBWar,         TRBValues.War_count, "" + TRBValues.War_cost, "" + TRBValues.War_combat + "/" + TRBValues.War_combatRedRider + "/" + TRBValues.War_combatGodsSword, s"""
                <div class=p><span class=cost-color>Cost:</span> ${TRBValues.War_cost} Power</div>
                <div class=p><span class=combat-color>Combat</span> ${TRBValues.War_combat} base, ${TRBValues.War_combatRedRider} with ${trbRef(TRBRedRider)}, ${TRBValues.War_combatGodsSword} once flipped to God's Sword</div>
                <div class=p>Spellbook: ${trbRef(TRBRedRider)}</div>"""
            ),
            (TRBFamine,      TRBValues.Famine_count, "" + TRBValues.Famine_cost, "" + TRBValues.Famine_combat, s"""<div class=p>Spellbook: ${trbRef(TRBBlackRider)}</div>"""),
            (TRBDeath,       TRBValues.Death_count, "" + TRBValues.Death_cost, "" + TRBValues.Death_combat, s"""<div class=p>Death counts as a Great Old One to Awaken Independent Great Old Ones.</div><div class=p>Spellbook: ${trbRef(TRBPaleRider)}</div>"""),
        ))
    }


    def owFactionOverlay(cheapMutants : Boolean, yogCurseDie : Boolean) = {
        val mutantQty = 4
        val mutantCost = if (cheapMutants) "1" else "2"
        def owRef(sb : Spellbook) = {
            val extra = sb match {
                case TheyBreakThrough => cheapMutants.?(", true").|("")
                case DreadCurse => yogCurseDie.?(", true").|("")
                case _ => ""
            }
            s"""<span class="ability-color pointer" onclick="onExternalClick('OW', '${sb.name}'$extra)">${sb.name}</span>"""
        }
        faction(OW, "info:ow-background", BeyondOne, "Action: Cost 1", "Select one of your your Units with a Cost of 3+ in an Area that contains a Gate and no enemy Great Old Ones. Move that Unit, the Gate, and any Controlling Unit to any Area on the map that does not already have a Gate.",
            $(TheyBreakThrough, ChannelPower, DragonAscending, DragonDescending), $(
            (Acolyte,     6, "1", "0", s"""<div class=p>Spellbook: ${owRef(MillionFavoredOnes)}</div>"""),
            (Mutant,      mutantQty, mutantCost, "1", s"""<div class=p>Spellbook: ${owRef(MillionFavoredOnes)}</div>"""),
            (Abomination, 3, "3", "2", s"""<div class=p>Spellbooks: ${owRef(MillionFavoredOnes)}, ${owRef(DreadCurse)}</div>"""),
            (SpawnOW,     2, "4", "3", s"""<div class=p>Spellbooks: ${owRef(MillionFavoredOnes)}, ${owRef(DreadCurse)}</div>"""),
            (YogSothoth,  1, "6", calc(g => { implicit val gg : Game = g; 2 * g.factions.but(OW)./(fac => if (fac == TB) fac.factionGOOs.any.??(1) else fac.factionGOOs.num).sum }), s"""
                <div class=p>${cost(s"How to Awaken ${YogSothoth.name}:")}</div>
                <div class=p>${cost("1)")} You must have a Spawn of Yog-Sothoth on the Map.</div>
                <div class=p>${cost("2)")} Pay ${power(6)}. Replace the Spawn with Yog-Sothoth.</div>
                <div class=p>${combat} Equal to twice the number of enemy-Controlled Faction Great Old Ones in play.</div>
                <div class=p>${ref(KeyAndGate)} ${cost("(Ongoing):")} Yog-Sothoth counts as a Gate for every purpose, except for The Beyond One ability. Yog-Sothoth is not Controlled by any Cultist, and can exist in the same Area as another Gate.</div>"""
            ),
        ), setup = true)
    }

    // Renamed player's full name, shown to the right of the faction name on its card.
    def factionPlayerName(f : Faction) : String = currentGame./~(_.playerNames.get(f))./(n =>
        s"""<span style="color:white; font-size:55%; font-variant:normal; margin-left:0.6em; white-space:nowrap;">${n}</span>""").|("")

    def faction(f : Faction, background : String, unique : Spellbook, uniquePhase : String, uniqueText : String, miscSpellbooks : $[Spellbook], units : $[(UnitClass, Int, String, String, String)], footer : String = "", setup : Boolean = false, sbLine : String = "", uniqueLink : Boolean = false) = {
        val backgroundUrl = if (background.startsWith("data:")) background else imageSource(background)
        s"""
        <table class="faction-table" style="background-image:url(${backgroundUrl})">
            <thead>
                <tr>
                    <th style=width:9%>
                    </th>
                    <th style=width:18%>
                    </th>
                    <th style=width:4%>
                    </th>
                    <th style=width:7%>
                    </th>
                    <th style=width:7%>
                    </th>
                    <th style=width:55%>
                    </th>
                </tr>
            </thead>
            <tbody>
                <tr>
                    <td colspan=6>
                        <div style="padding-left: 3ex; padding-right: 3ex; padding-bottom: 1ex;">
                            <div class="h1 abaddon">${f.name}${factionPlayerName(f)}</div>
                            <div class="border-outer">
                                <div class="border-inner">
                                    ${
                                        if (uniqueLink) reference(f, unique)
                                        else s"""<span class=ability-color>${unique.name}</span>"""
                                    }
                                    <span class=cost-color>(${uniquePhase}):</span>
                                    <span>${uniqueText}</span>
                                </div>
                            </div>
                        </div>
                    </td>
                </tr>
                ${
                    // Setup + Spellbooks line, just below the unique-power box and
                    // above the unit table. "Setup" (when the faction has custom,
                    // non-predetermined setup) is a clickable link styled exactly
                    // like a spellbook reference; it opens the faction's setup text
                    // overlay via onExternalClick('<short>','Setup').
                    val setupLink =
                        if (setup) s"""<span class="ability-color pointer" onclick="onExternalClick('${f.short}', 'Setup')">Setup</span>&nbsp;&nbsp;&nbsp;"""
                        else ""
                    // The Invasion (TI): two owner-requested reference-card links, Portents
                    // and Lord's Shadows (verbatim rules text pasted from the faction's own
                    // reference cards), placed between Setup and the Spellbooks line.
                    val tiExtraLinks =
                        if (f == TI) s"""<span class="ability-color pointer" onclick="onExternalClick('TI', 'Portents')">Portents</span>&nbsp;&nbsp;&nbsp;<span class="ability-color pointer" onclick="onExternalClick('TI', 'Lords Shadows')">Lord's Shadows</span>&nbsp;&nbsp;&nbsp;"""
                        else ""
                    val sbPart =
                        if (sbLine.nonEmpty) sbLine
                        else if (miscSpellbooks.any)
                            "Spellbooks: " + miscSpellbooks./{ sb => s"""${reference(f, sb)}""" }.join(", ")
                        else ""
                    if (setupLink.nonEmpty || sbPart.nonEmpty) { s"""
                        <tr>
                            <td colspan=6>
                                <div style="padding-left: 3ex; padding-right: 3ex; padding-bottom: 1ex;">
                                    ${setupLink}${tiExtraLinks}${sbPart}
                                </div>
                            </td>
                        </tr>"""
                    }
                    else
                        ""
                }
                <tr>
                    <td colspan=2>
                        <div class=h3>Unit<sup><span class="deh3">(Total)</span></sup></div>
                    </td>
                    <td>
                    </td>
                    <td>
                        <div class=h3><span class=cost-color>Cost</span></div>
                    </td>
                    <td>
                        <div class=h3><span class=combat-color>Combat</span></div>
                    </td>
                    <td>
                        <div class=h3>Notes</div>
                    </td>
                </tr>
                <tr>
                    <td colspan=6>
                        <div class="separator">
                        </div>
                    </td>
                </tr>
                ${
                    units./{ case (uc, n, c, b, t) => s"""
                        <tr>
                            <td>
                                <img class="img"${
                                    // Owner request (2026-10-23): on DC's faction card, Y'Golonac's
                                    // silhouette reads too small next to its three non-GOO units, and
                                    // those three in turn read too large — rebalance both directions
                                    // off the shared 6ex baseline (.img's max-height) rather than
                                    // changing that baseline for every other faction.
                                    if (f == DC && uc == YgolonacDC) " style=\"max-height:7.5ex;\""
                                    else if (f == DC && (uc == MindlessHusk || uc == FallenProphet || uc == Acolyte)) " style=\"max-height:4.5ex;\""
                                    else ""
                                } src=${imageSource("info:" + f.short.toLowerCase + "-" + uc.name.toLowerCase.replace(" ", "-").replace("'", "").replace("(", "").replace(")", ""))}>
                            </td>
                            <td style="overflow-wrap:anywhere;">
                                <div class="unit-desc">
                                    <div class="p"><span class=unit-name>${uc.name}${(n > 1).??(s"""<sup>(${n})</sup>""")}</div>
                                    <div class="p"><span class=unit-type>${if (uc == PrismaticWell) "Gate" else uc.utype.name.replace("GOO", "Great Old One")}</div>
                                </div>
                            </td>
                            <td>
                            </td>
                            <td>
                                <span class=cost-color>${c}</span>
                            </td>
                            <td>
                                <span class=combat-color>${b}</span>
                            </td>
                            <td>
                                <div class="notes">
                                    ${t}
                                </div>
                            </td>
                        </tr>"""
                    }.join("""
                        <tr>
                            <td colspan=6>
                                <div class="separator">
                                </div>
                            </td>
                        </tr>""")
                }
                ${
                    if (footer.any) { s"""
                        <tr>
                            <td colspan=6>
                                <div class="separator">
                                </div>
                            </td>
                        </tr>
                        <tr>
                            <td colspan=6>
                                <div style="padding-left: 3ex; padding-right: 3ex; padding-top: 1ex; padding-bottom: 1ex;">
                                    <div class="p">${footer}</div>
                                </div>
                            </td>
                        </tr>"""
                    }
                    else
                        ""
                }
            </tbody>
        </table>"""
    }

}
