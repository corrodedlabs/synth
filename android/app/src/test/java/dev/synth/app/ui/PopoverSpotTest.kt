package dev.synth.app.ui

import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.DpRect
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

/** The arrange panel and the reactions open right over their buttons, or where the cards and a prompt that waits stay in view. */
class PopoverSpotTest {
    /** A window and what the native table answers for it: the seats, the highest a raised card reaches, and how wide and low a full hand and the auction's four cards are. */
    private class Window(
        val width: Int, val height: Int, val sideX: Float, val sideY: Float, val partnerY: Float, val raised: Float,
        full: Pair<Int, Int>, four: Pair<Int, Int>, low: Int, val top: Int = 0, val left: Int = 0,
    ) {
        val full = DpRect(full.first.dp, raised.dp, full.second.dp, low.dp)
        val four = DpRect(four.first.dp, raised.dp, four.second.dp, low.dp)

        val upright get() = height >= width && height >= 640
    }

    private val windows = listOf(
        Window(412, 915, 52f, 349.6f, 146.4f, 641.7f, full = 29 to 384, four = 109 to 304, low = 779),
        Window(360, 640, 52f, 262.8f, 118f, 445.5f, full = 59 to 302, four = 112 to 249, low = 547),
        Window(360, 800, 52f, 308.4f, 128f, 562.6f, full = 42 to 319, four = 103 to 259, low = 679),
        Window(384, 832, 52f, 325.6f, 142.0f, 583.2f, full = 39 to 346, four = 107 to 277, low = 708, top = 38),
        Window(393, 852, 52f, 328.1f, 136.3f, 597.2f, full = 37 to 357, four = 108 to 285, low = 725),
        Window(360, 780, 52f, 302.3f, 124.8f, 548.3f, full = 45 to 317, four = 104 to 256, low = 662),
        Window(430, 932, 52f, 355.5f, 149.1f, 653.3f, full = 31 to 400, four = 114 to 317, low = 794),
        Window(411, 914, 52f, 353.3f, 154f, 641f, full = 29 to 384, four = 109 to 303, low = 778, top = 50),
        Window(360, 640, 52f, 281.8f, 154f, 445.5f, full = 59 to 302, four = 112 to 249, low = 547, top = 50),
        Window(915, 412, 50f, 196.9f, 82.4f, 287.9f, full = 306 to 610, four = 379 to 536, low = 378),
        Window(640, 360, 48f, 164.9f, 72f, 251.6f, full = 216 to 424, four = 265 to 377, low = 330),
        Window(914, 411, 85f, 196.3f, 82.2f, 287.2f, full = 306 to 609, four = 379 to 535, low = 378, left = 50),
        Window(670, 740, 52f, 296.6f, 118.4f, 486.9f, full = 138 to 534, four = 226 to 444, low = 645),
        Window(800, 1280, 100f, 457.5f, 138f, 991.4f, full = 82 to 721, four = 227 to 574, low = 1229),
        Window(1280, 800, 153.6f, 338.5f, 112f, 529.3f, full = 258 to 1025, four = 440 to 841, low = 759),
        Window(412, 440, 52f, 204.4f, 118f, 288.2f, full = 89 to 325, four = 141 to 271, low = 385),
        Window(450, 400, 48f, 189.5f, 80f, 279.5f, full = 110 to 341, four = 164 to 288, low = 367),
    )

    private class Kind(val name: String, val buttons: Int, val button: DpSize, val gap: Dp, val atRight: Boolean)

    private val kinds = listOf(
        Kind("arrange", 4, ARRANGE_TILE, ARRANGE_GAP, atRight = false),
        Kind("reactions", 6, EMOTE_TILE, 0.dp, atRight = true),
    )

    private fun Window.seats(): List<Spot> =
        listOf(Spot(width / 2f, raised), Spot(width - sideX, sideY), Spot(width / 2f, partnerY), Spot(sideX, sideY))

    private fun Window.players(): List<DpRect> {
        val ring = if (width > height) LANDSCAPE_RING else PORTRAIT_RING
        return seats().drop(1).map { DpRect(it.x.dp - ring / 2, it.y.dp - ring / 2, it.x.dp + ring / 2, it.y.dp + ring / 2 + 23.dp) }
    }

    private fun Window.rather() = players() + DpRect(0.dp, 0.dp, width.dp, (top + 59).dp)

    private fun DpRect.over(other: DpRect) = left < other.right && right > other.left && top < other.bottom && bottom > other.top

    private fun Window.open(kind: Kind, must: List<DpRect>): DpRect {
        val room = popoverRoom(width.dp, height.dp, top.dp, left.dp, 0.dp)
        val cards = must.map { if (it == full || it == four) cardInView(it) else it }
        val spot = popoverSpot(room, kind.buttons, kind.button, kind.gap, kind.atRight, cards, rather())
        val size = popoverSize(kind.buttons, spot.columns, kind.button, kind.gap)
        val panel = DpRect(spot.x, spot.y, spot.x + size.width, spot.y + size.height)
        val where = "${kind.name} at ${width}x$height"
        assertTrue(panel.left >= left.dp && panel.top >= top.dp && panel.right <= width.dp && panel.bottom <= height.dp - 58.dp, "$where is off the screen or on the tools: $panel")
        assertEquals(0, kind.buttons % spot.columns, where)
        return panel
    }

    @Test
    fun `on an upright phone both open right over their buttons`() {
        for (window in windows.filter { it.upright }) for (kind in kinds) {
            val panel = window.open(kind, listOf(window.full))
            val where = "${kind.name} at ${window.width}x${window.height}"
            assertEquals(window.height.dp - 66.dp, panel.bottom, where)
            assertEquals(if (kind.atRight) window.width.dp - 12.dp else window.left.dp + 12.dp, if (kind.atRight) panel.right else panel.left, where)
        }
    }

    @Test
    fun `nothing opens over the cards' numbers and suits`() {
        for (window in windows) for (kind in kinds) {
            val panel = window.open(kind, listOf(window.full))
            val where = "${kind.name} at ${window.width}x${window.height}"
            assertTrue(!panel.over(cardInView(window.full)), "$where covers the hand: $panel")
            // Two rows of players and the hand leave no such room in the smallest split screen.
            if (window.height > 440) for (player in window.players()) assertTrue(!panel.over(player), "$where covers a player: $panel, $player")
        }
    }

    @Test
    fun `nor over the bids`() {
        for (window in windows) for (kind in kinds) {
            val seats = window.seats()
            val room = promptRoom(window.width.dp, window.height.dp, seats, window.four.top + 10.dp, 1f, window.top.dp, window.left.dp)
            val wide = room.panelWidth(13)
            val rows = (13 + room.columns(13) - 1) / room.columns(13)
            val tall = 52.dp + (4.dp + room.bidHeight) * rows
            val top = if (room.betweenSeats) (room.top + room.bottom - tall) / 2 else room.bottom - tall
            val bids = DpRect(room.centre - wide / 2, top, room.centre + wide / 2, top + tall)
            val panel = window.open(kind, listOf(window.four, bids))
            assertTrue(!panel.over(cardInView(window.four)) && !panel.over(bids), "${kind.name} at ${window.width}x${window.height} covers the hand or the bids: $panel, $bids")
        }
    }

    @Test
    fun `nor over Reveal trump`() {
        for (window in windows) for (kind in kinds) {
            val reveal = DpRect((window.width / 2f - 78).dp, window.raised.dp - 52.dp, (window.width / 2f + 78).dp, window.raised.dp - 8.dp)
            val panel = window.open(kind, listOf(window.full, reveal))
            assertTrue(!panel.over(cardInView(window.full)) && !panel.over(reveal), "${kind.name} at ${window.width}x${window.height} covers the hand or the button: $panel, $reveal")
        }
    }

    @Test
    fun `beside a hand with room next to it, it opens right over its button`() {
        val phone = windows.first { it.width == 915 }
        for (kind in kinds) assertEquals(412.dp - 66.dp, phone.open(kind, listOf(phone.full)).bottom, kind.name)
    }
}
