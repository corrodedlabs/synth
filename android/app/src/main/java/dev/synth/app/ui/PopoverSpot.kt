package dev.synth.app.ui

import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.DpRect
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.height
import androidx.compose.ui.unit.width

internal val POPOVER_PADDING = 6.dp
internal val ARRANGE_TILE = DpSize(56.dp, 48.dp)
internal val ARRANGE_GAP = 4.dp
internal val EMOTE_TILE = DpSize(48.dp, 48.dp)  // side by side, so each is as big as a finger needs
private val CLEAR = 8.dp           // between a popover and what it must not cover
private const val STEP = 4f        // how finely places are tried, in dp
private const val MUST = 100f      // what covering a square dp of a card or a prompt costs,
private const val RATHER = 1f      // and one of a player's name,
private const val AWAY = 4f        // against each dp further from the button that opened it
private const val ROW = 200f       // and each row more than one

/** The part of a card, from the highest it reaches, that keeps clear of a popover: its number and suit. */
private const val CARD_IN_VIEW = 0.55f

/** What of a card a popover may not cover. The rest, its lower edge, may be: right over the button is where players look. */
internal fun cardInView(card: DpRect): DpRect = card.copy(bottom = card.top + card.height * CARD_IN_VIEW)

/** How many buttons a popover has on each row, and where its top left corner goes. */
internal data class PopoverSpot(val columns: Int, val x: Dp, val y: Dp)

/** The part of the window popovers open in: inside a cutout, and above the hand's tools. */
internal fun popoverRoom(width: Dp, height: Dp, insetTop: Dp, insetLeft: Dp, insetRight: Dp) =
    DpRect(insetLeft + 12.dp, insetTop + 8.dp, width - insetRight - 12.dp, height - 66.dp)

internal fun popoverSize(buttons: Int, columns: Int, button: DpSize, gap: Dp): DpSize {
    val rows = (buttons + columns - 1) / columns
    return DpSize(
        button.width * columns + gap * (columns - 1) + POPOVER_PADDING * 2,
        button.height * rows + gap * (rows - 1) + POPOVER_PADDING * 2,
    )
}

/**
 * The place nearest its button (the bottom left corner of [room], or the right one with [atRight]) where a popover
 * keeps off [must], the cards ([cardInView]) and any prompt, and if it can off [rather], the players. On an upright phone
 * that is right over its button. Its buttons share fewer rows where that fits, and more beside the hand on a phone on its
 * side. Where nothing is free, it covers as little as possible.
 */
internal fun popoverSpot(
    room: DpRect,
    buttons: Int,
    button: DpSize,
    gap: Dp,
    atRight: Boolean,
    must: List<DpRect>,
    rather: List<DpRect>,
): PopoverSpot {
    var best = PopoverSpot(buttons, room.left, room.top)
    var least = Float.MAX_VALUE
    for (columns in (buttons downTo 2).filter { buttons % it == 0 }) {
        val size = popoverSize(buttons, columns, button, gap)
        val (w, h) = size.width.value to size.height.value
        val across = room.width.value - w
        val up = room.height.value - h
        if (across < 0 || up < 0) continue
        val rows = buttons / columns
        for (i in 0..(up / STEP).toInt()) for (j in 0..(across / STEP).toInt()) {
            val away = (i + j) * STEP * AWAY + (rows - 1) * ROW
            if (away >= least) break
            val x = if (atRight) room.right.value - w - j * STEP else room.left.value + j * STEP
            val y = room.bottom.value - h - i * STEP
            val cost = away + MUST * must.sumOfFloat { it.covered(x, y, w, h, CLEAR.value) } + RATHER * rather.sumOfFloat { it.covered(x, y, w, h, 0f) }
            if (cost < least) {
                least = cost
                best = PopoverSpot(columns, x.dp, y.dp)
            }
        }
    }
    return best
}

/** How much of this, with [clear] around it, a box covers. */
private fun DpRect.covered(x: Float, y: Float, w: Float, h: Float, clear: Float): Float {
    val across = minOf(x + w, right.value + clear) - maxOf(x, left.value - clear)
    val down = minOf(y + h, bottom.value + clear) - maxOf(y, top.value - clear)
    return if (across > 0 && down > 0) across * down else 0f
}

private inline fun List<DpRect>.sumOfFloat(of: (DpRect) -> Float): Float {
    var sum = 0f
    for (rect in this) sum += of(rect)
    return sum
}
