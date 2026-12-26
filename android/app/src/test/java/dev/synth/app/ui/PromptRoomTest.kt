package dev.synth.app.ui

import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

/** The bids and the trump cards have a place of their own in every window: no seat, name, call or card under them. */
class PromptRoomTest {
    /** A window and what the native table answers for it: table_fitted_layout's seats and table_fan_bounds' highest point. */
    private class Window(val width: Int, val height: Int, val sideX: Float, val sideY: Float, val partnerY: Float, val fanTop: Float, val top: Int = 0, val left: Int = 0)

    private val windows = listOf(
        Window(360, 640, 52f, 263.9f, 118f, 455.2f),
        Window(412, 915, 52f, 350.6f, 146.4f, 654.4f),
        Window(360, 800, 52f, 309.4f, 128f, 573.7f),
        Window(430, 932, 52f, 356.5f, 149.1f, 666.3f),
        Window(600, 960, 52f, 368.2f, 150f, 672.3f),
        Window(800, 1280, 100f, 457.9f, 138f, 1013.7f),
        Window(670, 740, 52f, 296.7f, 118.4f, 509.2f),
        Window(412, 440, 52f, 204.4f, 118f, 302.1f),
        Window(640, 360, 48f, 164.9f, 72f, 263.9f),
        Window(915, 412, 50f, 196.9f, 82.4f, 302f),
        Window(800, 360, 50f, 164.9f, 72f, 263.9f),
        Window(932, 430, 50f, 208f, 86f, 315.2f),
        Window(960, 600, 115.2f, 281.7f, 112f, 428.6f),
        Window(1280, 800, 153.6f, 338.5f, 112f, 556.3f),
        Window(450, 400, 48f, 189.5f, 80f, 293.2f),
        Window(320, 568, 52f, 262.4f, 118f, 403.9f),
        // with a camera hole: a Pixel 8 both ways, a small phone, a foldable, and phones on their side
        Window(411, 914, 52f, 354.3f, 154f, 653.6f, top = 50),
        Window(914, 411, 85f, 196.3f, 82.2f, 301.3f, left = 50),
        Window(360, 640, 52f, 282.9f, 154f, 455.2f, top = 50),
        Window(670, 740, 52f, 315.4f, 154f, 509.2f, top = 50),
        Window(832, 384, 82f, 179.7f, 76.8f, 281.5f, left = 47),
        Window(640, 360, 82f, 164.9f, 72f, 263.9f, left = 47),
    )

    private class Box(val left: Dp, val top: Dp, val right: Dp, val bottom: Dp) {
        fun gapTo(other: Box): Dp = maxOf(other.left - right, left - other.right, other.top - bottom, top - other.bottom)
    }

    private fun check(body: (Window, Float, PromptRoom, List<Spot>, String) -> Unit) {
        for (window in windows) for (text in listOf(1f, 1.3f)) {
            val seated = listOf(
                Spot(window.width / 2f, window.fanTop),
                Spot(window.width - window.sideX, window.sideY),
                Spot(window.width / 2f, window.partnerY),
                Spot(window.sideX, window.sideY),
            )
            val room = promptRoom(window.width.dp, window.height.dp, seated, window.fanTop.dp, text, window.top.dp, window.left.dp)
            body(window, text, room, room.seats(seated, 1f, window.width.dp, window.left.dp, 0.dp), "${window.width}x${window.height}, text $text")
        }
    }

    @Test
    fun `nothing lies under a prompt`() = check { window, text, room, seats, where ->
        val ring = if (window.width > window.height || room.crowded) LANDSCAPE_RING else PORTRAIT_RING
        val panel = Box(room.centre - room.width / 2, room.top, room.centre + room.width / 2, room.bottom)
        assertTrue(room.bottom + 7.9.dp <= window.fanTop.dp, "$where: the hand")
        for (seat in 1..3) {
            val x = seats[seat].x.dp
            val y = seats[seat].y.dp
            val name = if (seat == 2) 0.dp else 4.dp + (19 * text).dp
            val drawn = Box(x - ring / 2, y - ring / 2, x + ring / 2, y + ring / 2 + name)
            assertTrue(panel.gapTo(drawn) >= 7.9.dp, "$where: seat $seat is ${panel.gapTo(drawn)} from the prompt")
            // a seal, two digits and what is around them, on the side of the ring its player's call goes
            val seal = (20 * text + 22).dp
            val call = if (seat == 3) Box(x + ring / 2 + 5.dp, y - 21.dp, x + ring / 2 + 5.dp + seal, y + 21.dp)
            else Box(x - ring / 2 - 5.dp - seal, y - 21.dp, x - ring / 2 - 5.dp, y + 21.dp)
            assertTrue(panel.gapTo(call) >= 7.9.dp, "$where: seat $seat's call is ${panel.gapTo(call)} from the prompt")
            assertTrue(drawn.top >= 59.dp + window.top.dp || window.width > window.height && seat == 2, "$where: seat $seat reaches the score")
        }
    }

    @Test
    fun `the bids fit their room, on one row or two even ones, and are easy to touch`() = check { _, text, room, _, where ->
        for (bids in 1..13) {
            val columns = room.columns(bids)
            val rows = (bids + columns - 1) / columns
            assertTrue(rows <= 2 && columns * rows - bids <= 1, "$where: $bids bids on $rows rows of $columns")
            val tall = 12.dp + 40.dp + (4.dp + room.bidHeight) * rows
            assertTrue(tall <= room.bottom - room.top + 0.1.dp, "$where: $bids bids take $tall of ${room.bottom - room.top}")
            assertTrue(room.panelWidth(bids) <= room.width, where)
            val wide = (room.panelWidth(bids) - 12.dp - 4.dp * (columns - 1)) / columns
            assertTrue(wide >= 37.dp, "$where: a bid is $wide wide")
        }
        // larger text needs more room for the names
        assertTrue(room.bidHeight >= if (text == 1f) 40.dp else 37.dp, "$where: a bid is ${room.bidHeight} high")
    }

    @Test
    fun `the vote on a player who left lifts the side names off it, and only then`() {
        // the smallest split screen, normal and large type: the box begins at 248, across the names
        assertEquals(13.4.dp.value, sideLift(204.4f.dp, LANDSCAPE_RING, 1f, 248.dp).value, 0.01f)
        assertEquals(19.1.dp.value, sideLift(204.4f.dp, LANDSCAPE_RING, 1.3f, 248.dp).value, 0.01f)
        assertEquals(0.dp, sideLift(349.6f.dp, PORTRAIT_RING, 1.3f, 480.dp))
    }

    @Test
    fun `seats move only where there is too little room`() = check { window, text, room, _, where ->
        if (text == 1f) assertEquals(window.width == 412 && window.height == 440 || window.width == 450, room.crowded, where)
        if (window.height >= 800 || room.betweenSeats) assertFalse(room.sideY < window.sideY.dp, "$where: the side seats moved")
    }
}
