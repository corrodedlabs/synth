package dev.synth.app.ui

import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.coerceAtLeast
import androidx.compose.ui.unit.coerceIn
import androidx.compose.ui.unit.dp

internal val PORTRAIT_RING = 66.dp      // PARTNER_RING and the compact marker in native/src/table.c
internal val LANDSCAPE_RING = 52.dp
internal val NOTE_GAP = 5.dp            // between a ring and the call beside it
private const val SEAL_TEXT = 20f       // a bid's two digits, which grow with the phone's text size
private val SEAL_PADDING = 22.dp        // and the seal around them, with its tilt
private const val NAME_LINE = 19f       // a side seat's name, the same way
private val NAME_GAP = 4.dp             // and how far below the ring it is
internal val SCORE_ENDS = 59.dp          // where the score's last line and the menu button do: SCORE_ENDS in native/src/table.c

internal const val MAX_BID = 28
internal const val MIN_BID = 16
internal val BID_GAP = 4.dp
internal val BID_PADDING = 6.dp
internal val BID_HEADER = 40.dp
private val BID_HEIGHT = 48.dp          // what a finger needs
private val BID_LOWEST = 34.dp          // and the least it gets, in a very short window
private val BID_COMFORT = 40.dp         // the side seats go up beside the partner sooner than the bids get flatter than this
private val BID_WIDTH = 38.dp           // the narrowest a bid gets for all of them to share one row
private val BID_WIDEST = 60.dp
private val PANEL_NARROWEST = 280.dp
private val PANEL_WIDEST = 660.dp
private val CLEAR = 8.dp                // between a prompt and anything beside it
private val CROWDED_EDGE = 36.dp        // a side seat's centre from the screen's edge while three share a row

/** Where the table draws each seat, in dp: clear of a cutout already. */
internal data class Spot(val x: Float, val y: Float)

/**
 * The free place for the bids and the trump cards: clear of the hand, the seats, their names and their calls. Where
 * there is too little of it, the seats give way for as long as the auction lasts: [sideY] and [partnerY] are where
 * they sit then, and [crowded] says that all three share the row under the score, on smaller rings.
 */
internal data class PromptRoom(
    val centre: Dp,
    val top: Dp,
    val bottom: Dp,
    val width: Dp,
    val bidHeight: Dp,
    val sideY: Dp,
    val partnerY: Dp,
    val crowded: Boolean,
    val betweenSeats: Boolean,
) {
    /** The seats that far ([aside], 0 to 1) out of the prompts' way. */
    fun seats(seated: List<Spot>, aside: Float, width: Dp, insetLeft: Dp, insetRight: Dp): List<Spot> {
        val edge = if (crowded) CROWDED_EDGE else null
        val away = listOf(
            seated[0],
            Spot(edge?.let { (width - insetRight - it).value } ?: seated[1].x, sideY.value),
            Spot(seated[2].x, partnerY.value),
            Spot(edge?.let { (insetLeft + it).value } ?: seated[3].x, sideY.value),
        )
        return seated.zip(away) { from, to -> Spot(from.x + (to.x - from.x) * aside, from.y + (to.y - from.y) * aside) }
    }

    /** How many bids go on each row: all of them if they fit, or two even rows. */
    fun columns(bids: Int): Int = if (fitsOneRow(bids, width)) bids else (bids + 1) / 2

    fun panelWidth(bids: Int): Dp =
        minOf(width, PANEL_WIDEST, (BID_WIDEST + BID_GAP) * columns(bids) + BID_PADDING * 2).coerceAtLeast(minOf(width, PANEL_NARROWEST))
}

private fun fitsOneRow(bids: Int, width: Dp) =
    (BID_WIDTH + BID_GAP) * bids - BID_GAP <= minOf(width, PANEL_WIDEST) - BID_PADDING * 2

/** The panel's height with every bid still open, so that nothing moves as the bids go up. */
private fun panelHeight(rows: Int, bidHeight: Dp) = BID_PADDING * 2 + BID_HEADER + (BID_GAP + bidHeight) * rows

/** From a side seat's centre to where the space beside their call begins. */
internal fun callReach(ring: Dp, fontScale: Float): Dp = ring / 2 + NOTE_GAP + (SEAL_TEXT * fontScale).dp + SEAL_PADDING + CLEAR

/** How far up the side seats have to go for their names to keep clear of a box that begins at [top]. */
internal fun sideLift(sideY: Dp, ring: Dp, fontScale: Float, top: Dp): Dp =
    (sideY + ring / 2 + NAME_GAP + (NAME_LINE * fontScale).dp + CLEAR - top).coerceAtLeast(0.dp)

/** [fanTop] is the highest point of the hand, and [aboveScore] what a cutout takes above the score. */
internal fun promptRoom(
    width: Dp,
    height: Dp,
    spots: List<Spot>,
    fanTop: Dp,
    fontScale: Float,
    aboveScore: Dp = 0.dp,
    insetLeft: Dp = 0.dp,
    insetRight: Dp = 0.dp,
): PromptRoom {
    val landscape = width > height
    val ring = if (landscape) LANDSCAPE_RING else PORTRAIT_RING
    val bottom = fanTop - CLEAR
    val centre = width / 2
    val bids = MAX_BID - MIN_BID + 1
    val name = NAME_GAP + (NAME_LINE * fontScale).dp
    val sideY = spots[1].y.dp
    val partnerY = spots[2].y.dp
    fun bidHeight(rows: Int, room: Dp) = (BID_HEIGHT - (panelHeight(rows, BID_HEIGHT) - room) / rows).coerceIn(BID_LOWEST, BID_HEIGHT)

    // Sideways, the prompts go between the side seats and their calls, from the partner down to the hand.
    val call = callReach(ring, fontScale)
    val between = minOf(centre - spots[3].x.dp, spots[1].x.dp - centre) * 2 - call * 2
    if (landscape && fitsOneRow((bids + 1) / 2, between)) {
        val top = partnerY + ring / 2 + CLEAR
        val rows = if (fitsOneRow(bids, between)) 1 else 2
        return PromptRoom(centre, top, bottom, between, bidHeight(rows, bottom - top), sideY, partnerY, crowded = false, betweenSeats = true)
    }

    // Upright, they go across the screen between the side seats' names and the hand. The names come up to make room:
    // first towards the partner, then beside them.
    val across = minOf(centre - insetLeft, width - insetRight - centre) * 2 - 24.dp
    val rows = if (fitsOneRow(bids, across)) 1 else 2
    val underRing = name + CLEAR
    val belowPartner = partnerY + ring / 2 + NAME_GAP + ring + underRing
    val crowded = bottom - belowPartner < panelHeight(rows, BID_COMFORT)
    val seatRing = if (crowded) LANDSCAPE_RING else ring
    val highest = if (crowded) aboveScore + SCORE_ENDS + 2.dp + seatRing + underRing else belowPartner
    val tall = bidHeight(rows, bottom - highest)
    val side = minOf(sideY, bottom - panelHeight(rows, tall) - underRing - seatRing / 2)
    val top = side + seatRing / 2 + underRing
    val partner = minOf(if (crowded) maxOf(partnerY, side) else partnerY, top - CLEAR - seatRing / 2)
    return PromptRoom(centre, top, bottom, across, tall, side, partner, crowded, betweenSeats = false)
}
