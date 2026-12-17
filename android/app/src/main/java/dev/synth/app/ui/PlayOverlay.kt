package dev.synth.app.ui

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.FastOutSlowInEasing
import androidx.compose.animation.core.LinearEasing
import androidx.compose.animation.core.tween
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxScope
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.ExperimentalLayoutApi
import androidx.compose.foundation.layout.FlowRow
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.RowScope
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.absoluteOffset
import androidx.compose.foundation.layout.asPaddingValues
import androidx.compose.foundation.layout.captionBar
import androidx.compose.foundation.layout.displayCutout
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.widthIn
import androidx.compose.foundation.layout.windowInsetsPadding
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.BasicText
import androidx.compose.foundation.verticalScroll
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.mutableLongStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.setValue
import androidx.compose.ui.Alignment
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.graphics.lerp
import androidx.compose.ui.graphics.drawscope.translate
import androidx.compose.foundation.layout.defaultMinSize
import androidx.compose.foundation.interaction.collectIsPressedAsState
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.layout.onGloballyPositioned
import androidx.compose.ui.layout.positionInRoot
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.graphics.Brush
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.StrokeCap
import androidx.compose.ui.graphics.StrokeJoin
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.graphics.drawscope.scale
import androidx.compose.ui.graphics.vector.PathParser
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.selected
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.LayoutDirection
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.TURN_CLOCK_SECONDS
import dev.synth.app.GameController
import dev.synth.app.TableBridge
import dev.synth.app.TrumpReveal
import dev.synth.core.AbandonChoice
import dev.synth.core.ArrangementPreset
import dev.synth.core.GameModel
import dev.synth.core.GamePhase
import dev.synth.core.MatchSide
import dev.synth.core.PendingRequest
import dev.synth.core.PlayerProfile
import dev.synth.core.SUITS
import dev.synth.core.Suit
import dev.synth.core.playerProfile
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch

// ids must match the server's whitelist (UiOverlay.ts EMOTES)
private val EMOTES = listOf(
    "nice" to "👍",
    "ouch" to "😖",
    "wow" to "😮",
    "think" to "🤔",
    "laugh" to "😂",
    "fire" to "🔥",
)
private const val MAX_BID = 28
private const val LEAVE_ARM_MS = 4_000L
private const val RESULT_HOLD_MS = 700L
private val SHORT_LANDSCAPE = 550.dp  // seatSpots' and the table's short landscape: a phone on its side
private val SHORT_PORTRAIT = 700.dp   // below this, the prompts run out of room between the side seats and the fan
private val SHORT_RESULT = 420.dp     // below this, a phone on its side, the result panels tighten up to fit
private val TINY_PORTRAIT = 600.dp    // below this, the bids have to get flatter still to leave the side seats showing
private val BID_MIN_WIDTH = 36.dp     // the narrowest a bid button gets
private val BID_ONE_ROW = 760.dp      // a landscape screen this wide has room for every bid on one row
private const val SIDEWAYS_FAN_TOP = 0.74f // a phone on its side: where the fan starts, as a fraction of the height
private val HANDLE_CLEARANCE = 16.dp  // below a tablet's window handle
private val PORTRAIT_RING = 66.dp
private val LANDSCAPE_RING = 52.dp

// A text presentation selector keeps the suits in ink rather than emoji colours.
private val Suit.glyph: String
    get() = when (this) {
        Suit.HEARTS -> "♥︎"
        Suit.DIAMONDS -> "♦︎"
        Suit.CLUBS -> "♣︎"
        Suit.SPADES -> "♠︎"
    }
private val Suit.ink: Color get() = if (this == Suit.HEARTS || this == Suit.DIAMONDS) Red else Ink

/** Where the table draws each seat, in dp. */
private data class Spot(val x: Float, val y: Float)

/**
 * The table's own seat points (table_fitted_layout in native/src/table.c), so the rings line up with the cards: the
 * side seats sit level with the middle of the trick, which the table fits to the cards' size on screen. Seat 0 is
 * our card, except on a phone on its side, where our call shows a little above it.
 */
private fun seatSpots(width: Float, height: Float): List<Spot> {
    val l = TableBridge.layout(width, height)
    val ours = if (height <= 550 && width > height) height * 0.56f else l[7]
    return listOf(Spot(l[6], ours), Spot(l[0], l[1]), Spot(l[2], l[3]), Spot(l[4], l[5]))
}

/**
 * How far up the screen the top of the fan reaches in portrait, as a share of its height, with a little clearance.
 * The table's camera comes closer as the screen gets squarer, and the cards don't quite give all of that back: this
 * line is measured from the table at aspects up to 1. A table wider than seatSpots' compact one holds its hand lower.
 */
private fun fanTopFromBottom(width: Dp, height: Dp): Float =
    if (width > 700.dp) 0.31f else 0.3f + 0.06f * maxOf(0f, width / height - 0.55f)

/** On a phone on its side, the prompts start below the partner's ring. The height is table_layout's top seat. */
private fun sidewaysPromptTop(height: Dp): Dp = (height * 0.2f).coerceIn(72.dp, 88.dp) + 50.dp

private enum class Popover { NONE, MENU, SORT, EMOTE }

/**
 * Over the live table, in three bands: scores at the top, the table in the middle, and the turn and the
 * hand's tools at the bottom. Sound, sorting and reactions stay folded away until asked for. Nothing here
 * fills the screen with anything that takes touches, except the catcher behind an open popover: the boxes
 * are layout only, and each real control or panel takes its own.
 */
@Composable
internal fun PlayOverlay(controller: GameController, onHelp: () -> Unit = {}) {
    BoxWithConstraints(Modifier.fillMaxSize()) {
        val width = maxWidth
        val height = maxHeight
        val landscape = width > height
        val model = controller.uiModel
        val pending = model.pendingRequest
        val spots = remember(width, height) { seatSpots(width.value, height.value) }
        val showingResult = model.phase == GamePhase.HAND_FINISHED || model.phase == GamePhase.FINISHED
        var popover by remember { mutableStateOf(Popover.NONE) }
        val toggle = { which: Popover -> popover = if (popover == which) Popover.NONE else which }
        var flyingTrump by remember { mutableStateOf<Suit?>(null) }
        val thump = rememberThump()
        var thumpsSeen by remember { mutableStateOf(controller.thumps) }
        LaunchedEffect(controller.thumps) {
            if (controller.thumps != thumpsSeen) {
                thumpsSeen = controller.thumps
                thump()
            }
        }

        // Only the cutout: the app is immersive, and the default theme's hidden action bar reports hidden
        // bars as 158px/68px through the safe-drawing insets, which would push the HUD into the seats.
        val inset = WindowInsets.displayCutout.asPaddingValues()
        val insetLeft = inset.calculateLeftPadding(LayoutDirection.Ltr)
        val insetRight = inset.calculateRightPadding(LayoutDirection.Ltr)
        val safe = Modifier.fillMaxSize().windowInsetsPadding(WindowInsets.displayCutout)

        // A result card covers the middle of the table, so the names would only peek out around it.
        if (!showingResult) {
            for (seat in 1..3) {
                SeatMarker(controller, seat, spots[seat], landscape, width, insetLeft, insetRight)
            }
        }
        // A tablet draws its window handle at the top centre, over the score. The score only has to clear
        // the handle itself: dropping it the caption bar's full height would push it into the partner's seat.
        val handle = if (WindowInsets.captionBar.asPaddingValues().calculateTopPadding() > 0.dp) HANDLE_CLEARANCE else 0.dp
        Box(safe) {
            TopBar(model, landscape, width < 360.dp, Modifier.align(Alignment.TopCenter).padding(top = handle), onMenu = { toggle(Popover.MENU) })
            BottomBar(controller, landscape, Modifier.align(Alignment.BottomCenter), onSort = { toggle(Popover.SORT) }, onEmote = { toggle(Popover.EMOTE) })
        }

        // In portrait the prompts sit just above the fan, where the player is already looking. A landscape
        // fan leaves no room there. A phone on its side has none between the seats either, so they hang from
        // the top, below the partner's ring. A tablet's taller table has its middle free: they sit there,
        // level with the side seats, as they do on the web.
        val roomy = landscape && height > SHORT_LANDSCAPE
        val promptTop = when {
            roomy -> spots[1].y.dp - 60.dp
            landscape -> sidewaysPromptTop(height)
            else -> null
        }
        val promptPlace = if (promptTop != null) {
            Modifier.align(Alignment.TopCenter).padding(top = promptTop)
        } else {
            Modifier.align(Alignment.BottomCenter).padding(bottom = height * fanTopFromBottom(width, height))
        }
        if (controller.canExpose) {
            PaperButton(
                "Reveal trump",
                { controller.exposeTrump() },
                // In landscape the prompts' place is over the trick, so this one waits beside the fan. On a phone
                // on its side the fan reaches that far, so it goes above the reactions, clear of the last card.
                (when {
                    roomy -> Modifier.align(Alignment.BottomEnd).padding(end = 72.dp + insetRight, bottom = 14.dp)
                    landscape -> Modifier.align(Alignment.BottomEnd).padding(end = 12.dp + insetRight, bottom = 60.dp)
                    else -> promptPlace
                }).testTag("expose-button"),
                fill = PaperLight.copy(alpha = 0.92f),
                spacing = 0.6f,
                horizontal = 22.dp,
            )
        }
        when (pending) {
            is PendingRequest.Bid -> BidPanel(
                minBid = pending.minBid,
                opening = model.bidsPlaced == 0,
                holder = model.highBidder?.takeIf { it != 0 }?.let { model.seatNames?.getOrNull(it) },
                matchUs = model.matchUs,
                matchThem = model.matchThem,
                matchTarget = model.matchTarget,
                landscape = landscape,
                rowHeight = when {
                    landscape -> if (width < BID_ONE_ROW) 40.dp else 42.dp
                    height < TINY_PORTRAIT -> 34.dp
                    height < SHORT_PORTRAIT -> 40.dp
                    else -> 42.dp
                },
                modifier = promptPlace,
                maxWidth = width,
                onBid = controller::bid,
                onPass = controller::pass,
            )
            PendingRequest.Trump -> if (flyingTrump == null) {
                TrumpPanel(promptPlace, pickScale(width, height, landscape), onSuit = {
                    flyingTrump = it
                    controller.chooseTrump(it)
                })
            }
            else -> Unit
        }

        flyingTrump?.let { suit ->
            FlyingTrump(suit, pickScale(width, height, landscape), width, height, promptTop, onDone = {
                flyingTrump = null
                controller.thump()
            })
        }
        controller.trumpReveal?.let { TrumpRevealOverlay(it, width, height) }
        if (model.phase == GamePhase.HAND_FINISHED) HandResultPanel(controller, width, height)
        if (model.phase == GamePhase.FINISHED) MatchOverPanel(controller, width, height)

        // Announcements never take touches. They keep to whichever part of the table a prompt leaves free.
        controller.moment?.let { moment ->
            val top = when {
                // On a tablet the gap between the partner's card and yours, level with the side seats, is free.
                roomy && model.phase == GamePhase.PLAYING -> spots[1].y.dp - 20.dp
                landscape -> height * 0.24f
                pending != null || model.phase == GamePhase.BIDDING || model.phase == GamePhase.CHOOSING_TRUMP -> height * 0.30f
                else -> height * 0.62f
            }
            MomentBanner(moment.title, moment.detail, Modifier.align(Alignment.TopCenter).padding(top = top))
        }
        if (model.phase == GamePhase.BIDDING || model.phase == GamePhase.CHOOSING_TRUMP) {
            controller.bidNotes.forEach { note ->
                // Our own note would land on the prompt, which already says where the bid stands.
                if (note.seat != 0 || pending == null) {
                    key(note.seat, note.text) {
                        BidNoteAt(note.text, spots[note.seat], note.seat, landscape, width, height, insetLeft, insetRight, onLand = controller::thump)
                    }
                }
            }
        }
        controller.emotes.forEach { note ->
            key(note.key) { EmoteBubble(note.glyph, spots[note.seat], note.seat) }
        }

        controller.abandonedName?.let { name ->
            AbandonPanel(name, controller, Modifier.align(Alignment.TopCenter).padding(top = height * 0.06f).width(minOf(width * 0.86f, 420.dp)))
        }

        if (popover != Popover.NONE) {
            val source = remember { MutableInteractionSource() }
            Box(Modifier.fillMaxSize().clickable(source, indication = null) { popover = Popover.NONE })
            Box(safe) {
                val close = { popover = Popover.NONE }
                val belowTop = Modifier.align(Alignment.TopStart).padding(start = 12.dp, top = 58.dp)
                val aboveBottom = Modifier.padding(start = 12.dp, end = 12.dp, bottom = 66.dp)
                when (popover) {
                    Popover.MENU -> MenuPanel(controller, belowTop, onHelp = { close(); onHelp() })
                    Popover.SORT -> Popped(aboveBottom.align(Alignment.BottomStart)) { ArrangeTiles(controller, close) }
                    Popover.EMOTE -> Popped(aboveBottom.align(Alignment.BottomEnd)) { EmoteStrip(controller, close) }
                    Popover.NONE -> Unit
                }
            }
        }
    }
}

// --- the HUD ---

@Composable
private fun TopBar(model: GameModel, landscape: Boolean, narrow: Boolean, modifier: Modifier, onMenu: () -> Unit) {
    val compact = landscape || narrow
    Row(modifier.fillMaxWidth().padding(horizontal = if (narrow) 8.dp else 12.dp, vertical = 6.dp), verticalAlignment = Alignment.Top) {
        if (landscape) {
            // A landscape table seats the partner high up in the top centre, so the score moves over beside the menu.
            RoundButton(onMenu, "Menu", "menu") { MenuIcon() }
            Spacer(Modifier.size(10.dp))
            ScoreBoard(model, compact)
            Spacer(Modifier.weight(1f))
            Contract(model)
        } else {
            Box(Modifier.weight(1f), contentAlignment = Alignment.CenterStart) {
                RoundButton(onMenu, "Menu", "menu") { MenuIcon() }
            }
            ScoreBoard(model, compact)
            Box(Modifier.weight(1f), contentAlignment = Alignment.CenterEnd) { Contract(model) }
        }
    }
}

/** Match pips for each side, then both teams' card points racing from opposite ends toward the bid line. */
@Composable
private fun ScoreBoard(model: GameModel, compact: Boolean) {
    val ours = model.bidWinner == 0 || model.bidWinner == 2
    val bid = model.finalBid
    val ourGoal = bid?.let { if (ours) it else 29 - it }
    val theirGoal = bid?.let { if (ours) 29 - it else it }
    val ourClinched = ourGoal != null && model.score >= ourGoal
    val theirClinched = theirGoal != null && model.theirScore >= theirGoal
    val words = when {
        bid == null -> "${model.score} – ${model.theirScore} this hand"
        ours && ourClinched -> "you made your bid with ${model.score}"
        !ours && ourClinched -> "you set their bid with ${model.score}"
        ours -> "you ${model.score} of $ourGoal, them ${model.theirScore} of $theirGoal"
        else -> "you ${model.score} of $ourGoal to set, them ${model.theirScore} of $theirGoal"
    }
    val numSize = if (compact) 12 else 13
    val goalSize = if (compact) 10 else 11
    val barWidth = if (compact) 84.dp else 104.dp
    Column(
        Modifier.semantics(mergeDescendants = true) {
            contentDescription = "Match ${model.matchUs} to ${model.matchThem}, first to ${model.matchTarget}. $words"
        },
        horizontalAlignment = Alignment.CenterHorizontally,
        verticalArrangement = Arrangement.spacedBy(3.dp),
    ) {
        Column(horizontalAlignment = Alignment.End, verticalArrangement = Arrangement.spacedBy(3.dp)) {
            Pips("You", model.matchUs, model.matchTarget, Red)
            Pips("Them", model.matchThem, model.matchTarget, Indigo)
        }
        Row(
            Modifier.testTag("hand-score"),
            horizontalArrangement = Arrangement.spacedBy(if (compact) 5.dp else 6.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            HandSideNumber(
                points = model.score,
                bidGoal = if (bid != null && ours) bid else null,
                color = if (ourClinched) Green else Red,
                bold = (bid != null && ours) || ourClinched,
                numSize = numSize,
                goalSize = goalSize,
            )
            BrushLine(model.score, model.theirScore, bid, ours, Modifier.size(width = barWidth, height = 10.dp))
            HandSideNumber(
                points = model.theirScore,
                bidGoal = if (bid != null && !ours) bid else null,
                color = Indigo,
                bold = (bid != null && !ours) || theirClinched,
                numSize = numSize,
                goalSize = goalSize,
            )
        }
    }
}

@Composable
private fun HandSideNumber(points: Int, bidGoal: Int?, color: Color, bold: Boolean, numSize: Int, goalSize: Int) {
    Row(verticalAlignment = Alignment.Bottom) {
        SansTxt(
            text = "$points",
            size = numSize,
            weight = if (bold) FontWeight.W700 else FontWeight.W600,
            color = if (bold) color else color.copy(alpha = 0.72f),
            spacing = 0f,
            maxLines = 1,
        )
        if (bidGoal != null) {
            SansTxt(
                text = "/$bidGoal",
                size = goalSize,
                weight = FontWeight.W500,
                color = color.copy(alpha = 0.58f),
                spacing = 0f,
                maxLines = 1,
            )
        }
    }
}

/** The bid as a small seal over the trump: a face-down card while it's hidden, and the suit once it's out. */
@Composable
private fun Contract(model: GameModel) {
    val bid = model.finalBid ?: return
    val suit = model.trumpSuit
    val ours = model.bidWinner == 0 || model.bidWinner == 2
    val whose = when (val winner = model.bidWinner) {
        null -> "bid"
        0 -> "your bid"
        else -> (model.seatNames?.getOrNull(winner) ?: "their") + "'s bid"
    }
    val ownerTag = when (val winner = model.bidWinner) {
        null -> null
        0 -> "Your bid"
        2 -> "Partner"
        else -> model.seatNames?.getOrNull(winner) ?: "Their bid"
    }
    val trumpWords = when {
        suit == null -> "Trump hidden"
        model.trumpExposed -> "Trump ${suit.id}"
        else -> "Trump ${suit.id}, still hidden"
    }
    Column(
        Modifier.testTag("contract").semantics(mergeDescendants = true) { contentDescription = "Bid $bid, $whose. $trumpWords" },
        horizontalAlignment = Alignment.CenterHorizontally,
        verticalArrangement = Arrangement.spacedBy(3.dp),
    ) {
        Seal("$bid", size = 17, horizontal = 7.dp, vertical = 3.dp, thump = false)
        if (ownerTag != null) {
            SansTxt(
                ownerTag,
                Modifier.widthIn(max = 64.dp),
                size = 10,
                weight = FontWeight.W600,
                color = if (ours) Red else Indigo,
                spacing = 0f,
                maxLines = 1,
            )
        }
        Box(contentAlignment = Alignment.Center) {
            SuitCard(suit ?: Suit.SPADES, if (suit != null && model.trumpExposed) 0f else 1f, Modifier.size(width = 26.dp, height = 38.dp), glyphSize = 17)
            // A hidden trump we chose: the back says it's hidden, and the suit on it reminds us what it is.
            if (suit != null && !model.trumpExposed) {
                Box(Modifier.size(18.dp).background(PaperLight.copy(alpha = 0.9f), RoundedCornerShape(50)), contentAlignment = Alignment.Center) {
                    SuitGlyph(suit, 13)
                }
            }
        }
    }
}

/** Seconds left on our card once they're down to the last TURN_CLOCK_SECONDS, ticking; null before then. */
@Composable
private fun turnClock(deadline: Long?): Int? {
    if (deadline == null) return null
    var now by remember(deadline) { mutableLongStateOf(System.currentTimeMillis()) }
    LaunchedEffect(deadline) {
        while (now < deadline) {
            delay(250)
            now = System.currentTimeMillis()
        }
    }
    val left = ((deadline - now + 999) / 1000).toInt().coerceAtLeast(0)
    return if (left <= TURN_CLOCK_SECONDS) left else null
}

private fun turnWord(phase: GamePhase): String = when (phase) {
    GamePhase.BIDDING -> "bidding"
    GamePhase.CHOOSING_TRUMP -> "choosing trump"
    else -> "playing"
}

/** The tools for the hand either side of whose turn it is. The result cards speak for themselves, so the turn is quiet then. */
@Composable
private fun BottomBar(controller: GameController, landscape: Boolean, modifier: Modifier, onSort: () -> Unit, onEmote: () -> Unit) {
    val model = controller.uiModel
    val pending = model.pendingRequest
    val yourTurn = pending is PendingRequest.Play
    val turn = model.activePlayer
    val status = when {
        yourTurn -> "Your turn"
        turn != null && turn != 0 && pending == null && model.phase != GamePhase.HAND_FINISHED && model.phase != GamePhase.FINISHED ->
            (model.seatNames?.getOrNull(turn) ?: "They") + " is " + turnWord(model.phase)
        pending != null -> ""
        controller.statusText == "Your turn" -> ""
        controller.statusText == "Dealing…" && model.hand.isNotEmpty() -> ""
        else -> controller.statusText
    }
    Row(modifier.fillMaxWidth().padding(start = 12.dp, end = 12.dp, bottom = 14.dp), verticalAlignment = Alignment.CenterVertically) {
        Box(Modifier.size(44.dp)) {
            if (controller.canArrange) {
                RoundButton(onSort, "Sort your hand", "sort") { SortIcon() }
            }
        }
        // In landscape the fan comes down to here, so the words keep beside it.
        Box(Modifier.weight(1f).padding(horizontal = 8.dp), contentAlignment = if (landscape) Alignment.CenterStart else Alignment.Center) {
            if (status.isNotEmpty()) {
                val clock = if (yourTurn) turnClock(controller.turnDeadline) else null
                Row(verticalAlignment = Alignment.CenterVertically) {
                    Txt(
                        status,
                        Modifier.testTag("status").widthIn(max = if (landscape) 150.dp else 280.dp),
                        size = if (yourTurn) 20 else 15,
                        weight = if (yourTurn) FontWeight.W600 else FontWeight.W400,
                        color = if (yourTurn) Green else Ink,
                        opacity = if (yourTurn) 1f else 0.75f,
                        maxLines = 2,
                    )
                    if (clock != null) {
                        Txt(" · $clock", Modifier.testTag("turn-clock"), size = 20, weight = FontWeight.W600, color = Red)
                    }
                }
            }
        }
        Box(Modifier.size(44.dp)) {
            if (model.phase != GamePhase.FINISHED) {
                RoundButton(onEmote, "Send a reaction", "emote") { BasicText("🙂", style = TextStyle(fontSize = 20.sp, color = Color.Black)) }
            }
        }
    }
}

@Composable
private fun RoundButton(onClick: () -> Unit, description: String, tag: String, content: @Composable BoxScope.() -> Unit) {
    Pressable(
        onClick,
        Modifier.size(44.dp).testTag(tag).semantics { contentDescription = description },
        shape = RoundedCornerShape(999.dp),
        fill = PaperLight.copy(alpha = 0.72f),
        border = Ink.copy(alpha = 0.3f),
        content = content,
    )
}

/** Three bars. Drawn rather than typed: a font's symbols sit off centre in a round button. */
@Composable
private fun MenuIcon() {
    Canvas(Modifier.size(18.dp)) {
        val line = 1.6.dp.toPx()
        val ink = Ink.copy(alpha = 0.8f)
        for (y in listOf(0.22f, 0.5f, 0.78f)) {
            drawLine(ink, Offset(size.width * 0.08f, size.height * y), Offset(size.width * 0.92f, size.height * y), line, StrokeCap.Round)
        }
    }
}

/** An arrow up beside an arrow down, balanced about the button's centre. */
@Composable
private fun SortIcon() {
    Canvas(Modifier.size(20.dp)) {
        val line = 1.6.dp.toPx()
        val ink = Ink.copy(alpha = 0.8f)
        val w = size.width
        val h = size.height
        val head = w * 0.16f
        fun arrow(x: Float, tip: Float, tail: Float) {
            val back = if (tip < tail) head else -head
            drawLine(ink, Offset(x, tip), Offset(x, tail), line, StrokeCap.Round)
            drawLine(ink, Offset(x, tip), Offset(x - head, tip + back), line, StrokeCap.Round)
            drawLine(ink, Offset(x, tip), Offset(x + head, tip + back), line, StrokeCap.Round)
        }
        arrow(w * 0.3f, h * 0.12f, h * 0.88f)
        arrow(w * 0.7f, h * 0.88f, h * 0.12f)
    }
}

/** A folded-away row of tools, opened from one of the bars. */
@Composable
private fun Popped(modifier: Modifier, content: @Composable () -> Unit) {
    Panel(modifier, fill = PaperLight, padding = 6.dp, entering = true) { content() }
}

@Composable
private fun MenuPanel(controller: GameController, modifier: Modifier, onHelp: () -> Unit) {
    val model = controller.uiModel
    Panel(modifier.width(210.dp), fill = PaperLight, padding = 10.dp, entering = true) {
        Row(Modifier.fillMaxWidth().padding(horizontal = 4.dp, vertical = 6.dp), horizontalArrangement = Arrangement.SpaceBetween) {
            Txt("Tricks", size = 16, opacity = 0.72f, maxLines = 1)
            Txt("${model.tricks} – ${model.theirTricks}", size = 16, weight = FontWeight.W600, spacing = 0f, maxLines = 1)
        }
        Spacer(Modifier.size(4.dp))
        Pressable(
            { controller.toggleMute() },
            Modifier.fillMaxWidth().heightIn(min = 44.dp).testTag("mute"),
            border = Ink.copy(alpha = 0.3f),
        ) {
            Row(verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(6.dp)) {
                SoundIcon(controller.muted)
                Txt(if (controller.muted) "Sound off" else "Sound on", size = 16, maxLines = 1)
            }
        }
        Spacer(Modifier.size(6.dp))
        Pressable(
            { controller.toggleReduceMotion() },
            Modifier.fillMaxWidth().heightIn(min = 44.dp).testTag("reduce-motion"),
            border = Ink.copy(alpha = 0.3f),
        ) {
            Txt(if (controller.reduceMotion) "Reduced motion: on" else "Reduced motion: off", size = 16, maxLines = 1)
        }
        Spacer(Modifier.size(6.dp))
        Pressable(
            { controller.toggleDiagnostics() },
            Modifier.fillMaxWidth().heightIn(min = 44.dp).testTag("diagnostics"),
            border = Ink.copy(alpha = 0.3f),
        ) {
            Txt(if (controller.diagnostics) "Diagnostics: on" else "Diagnostics: off", size = 16, maxLines = 1)
        }
        Spacer(Modifier.size(6.dp))
        Pressable(
            onHelp,
            Modifier.fillMaxWidth().heightIn(min = 44.dp).testTag("menu-help"),
            border = Ink.copy(alpha = 0.3f),
        ) {
            Txt("How to play", size = 16, maxLines = 1)
        }
        if (model.phase != GamePhase.FINISHED) {
            Spacer(Modifier.size(6.dp))
            LeaveMatchChip(controller)
        }
    }
}

/**
 * `.seat-name-label`: the ensō with the player's face in it and their name below. Drawn here rather than by
 * the table so it keeps clear of a cutout and of the result cards. The ring breathes on their turn and the
 * face pops when they make a call.
 */
@Composable
private fun SeatMarker(controller: GameController, seat: Int, spot: Spot, landscape: Boolean, screenWidth: Dp, insetLeft: Dp, insetRight: Dp) {
    val model = controller.uiModel
    val member = model.seatMembers?.getOrNull(seat) ?: return
    val profile = playerProfile(member, model.members)
    val active = model.activePlayer == seat
    val ring = if (landscape) LANDSCAPE_RING else PORTRAIT_RING
    val cx = seatCentre(spot, ring, screenWidth, insetLeft, insetRight)
    val top = spot.y.dp - ring / 2

    Box(
        Modifier
            .absoluteOffset(cx - ring / 2, top)
            .size(ring)
            .testTag("seat-marker-$seat")
            .drawBehind {
                if (active) {
                    // Whose turn should read at a glance: a wash of red behind the ring.
                    drawCircle(
                        Brush.radialGradient(0.6f to Red.copy(alpha = 0.2f), 1f to Red.copy(alpha = 0f), radius = size.minDimension * 0.66f),
                        radius = size.minDimension * 0.66f,
                    )
                }
            },
        contentAlignment = Alignment.Center,
    ) {
        BrushedEnso(active)
        SeatFace(profile, controller.bidNotes.firstOrNull { it.seat == seat }?.text, controller.trickWin?.takeIf { it.seat == seat }?.key, landscape)
    }
    // The partner's name and "partner" sit right of their ring, and their turn word left of it, so their card can
    // lie just under the ring and read as theirs. The side seats keep their names below the ring.
    val partner = seat == 2
    val centreY = spot.y.dp
    val beside = cx + ring / 2 + 8.dp
    val nameWidth = if (partner) (screenWidth - insetRight - 8.dp - beside).coerceAtMost(180.dp) else if (landscape) 72.dp else 96.dp
    val nameX = if (partner) beside else cx.coerceIn(insetLeft + nameWidth / 2, screenWidth - insetRight - nameWidth / 2) - nameWidth / 2
    Txt(
        profile.displayName,
        Modifier.absoluteOffset(nameX, if (partner) centreY - 20.dp else top + ring + 4.dp).width(nameWidth),
        size = 15,
        weight = if (active) FontWeight.W600 else FontWeight.W400,
        color = if (active) Red else Ink,
        opacity = if (active) 1f else 0.78f,
        align = if (partner) TextAlign.Start else TextAlign.Center,
        maxLines = 1,
    )
    if (partner) {
        Txt(
            "partner",
            Modifier.absoluteOffset(nameX, centreY + 2.dp).width(nameWidth),
            size = 12,
            opacity = 0.55f,
            align = TextAlign.Start,
            maxLines = 1,
        )
    }
    // Once their card is down the turn has moved on, though the next request may not have come yet: the
    // card flies out under this line.
    val playedThisTrick = model.playedCards.any { it.playerIndex == seat }
    if (active && !playedThisTrick && model.phase != GamePhase.HAND_FINISHED && controller.bidNotes.none { it.seat == seat }) {
        // A call takes over from this when it lands, beside the ring.
        val turnWidth = 110.dp
        Txt(
            turnWord(model.phase) + "…",
            if (partner) {
                Modifier.absoluteOffset(cx - ring / 2 - 8.dp - turnWidth, centreY - 10.dp).width(turnWidth)
            } else {
                Modifier.absoluteOffset(nameX, top + ring + if (landscape) 21.dp else 23.dp).width(nameWidth)
            },
            size = 15,
            weight = FontWeight.W600,
            color = Red,
            align = if (partner) TextAlign.End else TextAlign.Center,
            maxLines = 1,
        )
    }
}

private fun seatCentre(spot: Spot, ring: Dp, screenWidth: Dp, insetLeft: Dp, insetRight: Dp): Dp =
    spot.x.dp.coerceIn(insetLeft + ring / 2 + 2.dp, screenWidth - insetRight - ring / 2 - 2.dp)

@Composable
private fun SeatFace(profile: PlayerProfile, call: String?, won: Long?, landscape: Boolean) {
    // `seat-avatar-speak`
    val scale = remember { Animatable(1f) }
    val turn = remember { Animatable(0f) }
    val reduce = LocalReduceMotion.current
    LaunchedEffect(call) {
        if (call != null && !reduce) {
            scale.snapTo(0.9f)
            scale.animateTo(1.09f, tween(286))
            scale.animateTo(1f, tween(234))
        }
    }
    // Taking a trick gets a bigger, happier bounce.
    LaunchedEffect(won) {
        if (won != null && !reduce) {
            launch { turn.animateTo(-9f, tween(170)); turn.animateTo(0f, tween(300)) }
            scale.animateTo(1.45f, tween(170))
            scale.animateTo(1f, tween(300))
        }
    }
    val modifier = Modifier.graphicsLayer {
        scaleX = scale.value
        scaleY = scale.value
        rotationZ = turn.value
    }
    if (profile.isBot) {
        BasicText(profile.avatar, modifier, style = TextStyle(fontSize = (if (landscape) 19 else 23).sp, color = Color.Black))
    } else {
        Txt(profile.avatar, modifier, size = if (landscape) 18 else 21, weight = FontWeight.W600, color = accentColor(profile.accent), spacing = 0f)
    }
}

@Composable
internal fun SuitGlyph(suit: Suit, size: Int) {
    BasicText(suit.glyph, style = TextStyle(color = suit.ink, fontSize = size.sp))
}

private val SPEAKER = PathParser().parsePathString("M4 9.4v5.2h3.1l3.9 3.4V6L7.1 9.4H4Z").toPath()
private val WAVES = PathParser().parsePathString("M14.6 9.6a3.4 3.4 0 0 1 0 4.8M16.9 7.4a6.5 6.5 0 0 1 0 9.2").toPath()
private val CROSS = PathParser().parsePathString("m14.6 9.8 5 5m0-5-5 5").toPath()

/** The web's sound-on and sound-off icons. */
@Composable
private fun SoundIcon(muted: Boolean) {
    Canvas(Modifier.size(20.dp)) {
        val unit = size.width / 24f
        val line = Stroke(width = 1.5f, cap = StrokeCap.Round, join = StrokeJoin.Round)
        scale(unit, pivot = Offset.Zero) {
            drawPath(SPEAKER, Ink.copy(alpha = 0.85f), style = line)
            drawPath(if (muted) CROSS else WAVES, Ink.copy(alpha = 0.85f), style = line)
        }
    }
}

/** Leaving abandons the match for all four seats: the first tap only arms the button. */
@Composable
private fun LeaveMatchChip(controller: GameController) {
    var armed by remember { mutableStateOf(false) }
    LaunchedEffect(armed) {
        if (armed) {
            delay(LEAVE_ARM_MS)
            armed = false
        }
    }
    if (armed) {
        Chip("abandon the match?", { armed = false; controller.leaveMatch() }, Modifier.testTag("leave-confirm"), color = Red, armed = true)
    } else {
        Chip("leave match", { armed = true }, Modifier.testTag("leave-match"))
    }
}

@Composable
private fun EmoteStrip(controller: GameController, close: () -> Unit) {
    Row {
        EMOTES.forEach { (id, glyph) ->
            Pressable(
                { controller.sendEmote(id); close() },
                Modifier.size(40.dp).testTag("emote-$id"),
                shape = RoundedCornerShape(50),
                border = Color.Transparent,
            ) {
                BasicText(glyph, style = TextStyle(fontSize = 21.sp, color = Color.Black))
            }
        }
    }
}

@Composable
private fun ArrangeTiles(controller: GameController, close: () -> Unit) {
    val trump = controller.uiModel.trumpSuit
    val selected = controller.arrangement
    val choose = { preset: ArrangementPreset -> controller.arrange(preset); close() }
    Row(horizontalArrangement = Arrangement.spacedBy(4.dp)) {
        ArrangeTile("♠\uFE0E♥\uFE0E", "suit", selected == ArrangementPreset.SUIT, true, "arrange-suit") { choose(ArrangementPreset.SUIT) }
        ArrangeTile("J→7", "strength", selected == ArrangementPreset.STRENGTH, true, "arrange-strength") { choose(ArrangementPreset.STRENGTH) }
        ArrangeTile(trump?.glyph ?: "✦", "trump", selected == ArrangementPreset.TRUMP, trump != null, "arrange-trump") { choose(ArrangementPreset.TRUMP) }
        ArrangeTile("↺", "deal", selected == ArrangementPreset.DEAL, true, "arrange-deal") { choose(ArrangementPreset.DEAL) }
    }
}

@Composable
private fun ArrangeTile(glyph: String, label: String, selected: Boolean, enabled: Boolean, tag: String, onClick: () -> Unit) {
    Pressable(
        onClick,
        Modifier.size(width = 56.dp, height = 46.dp).testTag(tag).semantics { this.selected = selected },
        enabled = enabled,
        shape = RoundedCornerShape(9.dp),
        fill = if (selected) Color(0xFFE7CEA9).copy(alpha = 0.8f) else PaperLight.copy(alpha = 0.72f),
        border = Color(0xFF5B392A).copy(alpha = if (selected) 0.52f else 0.25f),
    ) {
        Column(horizontalAlignment = Alignment.CenterHorizontally) {
            BasicText(glyph, style = TextStyle(color = Color(0xFF724734), fontSize = 14.sp, fontWeight = FontWeight.W600))
            Txt(label, size = 11, opacity = 0.75f, spacing = 0f, maxLines = 1)
        }
    }
}

// --- bid and trump ---

/** Bids from here on win and lose twice the game points. Words on the panel only: the server keeps the score. */
private const val BOLD_BID = 20
private val BID_GAP = 4.dp
private val SealEdgeInk = Color(0xFF241C18)
private val SealEdgeRed = Color(0xFF7C2C21)
private val InkSoft = Color(0xFF6F625B)

private fun stakes(bid: Int) = if (bid >= BOLD_BID) "made +2, failed −2" else "made +1, failed −1"
private fun stakesBadge(bid: Int) = if (bid >= BOLD_BID) "±2 pts" else "±1 pt"
private fun fmtScore(n: Int) = if (n < 0) "−${-n}" else "$n"

/** How bold a bid is: 0 up to 19, rising to 1 at 28. */
private fun heat(bid: Int) = ((bid - (BOLD_BID - 1)).coerceAtLeast(0)).toFloat() / (MAX_BID - (BOLD_BID - 1))

private fun tone(bid: Int) = lerp(Ink, Red, heat(bid))

/**
 * The bid is a decision, not a form. The scale runs from the safe end to the bold one: the low bids are quiet ink,
 * and every step past 19 carries more of the seal's red, with a brush mark where the stakes double. What's picked
 * is filled in, in ink while it's safe and red once it's bold, under what it would win or lose.
 * The lowest bid starts picked. A touch on another bid picks it and a second touch on it bids it, so a slip of
 * the thumb can't bid 28 and the lowest bid is still one touch.
 */
@Composable
private fun MatchScorePill(
    matchUs: Int,
    matchThem: Int,
    matchTarget: Int,
    compact: Boolean = false,
    modifier: Modifier = Modifier,
) {
    val pointsLeft = matchTarget - matchUs
    val labelSize = if (compact) 11 else 12
    val scoreSize = if (compact) 12 else 13
    Row(
        modifier
            .background(if (compact) Ink.copy(alpha = 0.055f) else PaperLight.copy(alpha = 0.78f), RoundedCornerShape(999.dp))
            .border(1.dp, Ink.copy(alpha = if (compact) 0.12f else 0.16f), RoundedCornerShape(999.dp))
            .padding(horizontal = if (compact) 9.dp else 12.dp, vertical = if (compact) 3.dp else 5.dp),
        horizontalArrangement = Arrangement.spacedBy(if (compact) 4.dp else 5.dp, Alignment.CenterHorizontally),
        verticalAlignment = Alignment.CenterVertically,
    ) {
        SansTxt("You", size = labelSize, weight = FontWeight.W500, color = InkSoft, maxLines = 1)
        SansTxt(fmtScore(matchUs), size = scoreSize, weight = FontWeight.W600, color = Red, maxLines = 1)
        SansTxt("·", size = labelSize, weight = FontWeight.W500, color = InkSoft.copy(alpha = 0.6f), maxLines = 1)
        SansTxt("Them", size = labelSize, weight = FontWeight.W500, color = InkSoft, maxLines = 1)
        SansTxt(fmtScore(matchThem), size = scoreSize, weight = FontWeight.W600, color = Indigo, maxLines = 1)
        SansTxt("·", size = labelSize, weight = FontWeight.W500, color = InkSoft.copy(alpha = 0.6f), maxLines = 1)
        if (pointsLeft == 1) {
            SansTxt("1 to win", size = labelSize, weight = FontWeight.W600, color = Red, maxLines = 1)
        } else {
            SansTxt("First to $matchTarget", size = labelSize, weight = FontWeight.W500, color = InkSoft, maxLines = 1)
        }
    }
}

@Composable
private fun BidPanel(
    minBid: Int,
    opening: Boolean,
    holder: String?,
    matchUs: Int,
    matchThem: Int,
    matchTarget: Int,
    landscape: Boolean,
    rowHeight: Dp,
    modifier: Modifier,
    maxWidth: Dp,
    onBid: (Int) -> Unit,
    onPass: () -> Unit,
) {
    val values = (minBid..MAX_BID).toList()
    var chosen by remember(minBid) { mutableStateOf(minBid) }
    // a touch moved the pick: the stakes line says a second touch bids it
    var picked by remember(minBid) { mutableStateOf(false) }
    var answered by remember(minBid) { mutableStateOf(false) }
    val bid = { value: Int -> if (!answered) { answered = true; onBid(value) } }
    val pass = { if (!answered) { answered = true; onPass() } }
    val label = when {
        opening -> "Bid"
        holder != null -> "$holder · ${minBid - 1}"
        else -> "Beat ${minBid - 1}"
    }
    val short = rowHeight < 42.dp
    val padding = if (short) 6.dp else 9.dp
    val panelWidth = if (landscape) minOf(maxWidth - 240.dp, 660.dp) else minOf(maxWidth - 24.dp, 440.dp)

    @Composable
    fun RowScope.tile(value: Int) {
        BidTile(value, value == chosen, doubles = value == BOLD_BID && minBid < BOLD_BID, rowHeight) {
            if (value == chosen) bid(value) else { chosen = value; picked = true }
        }
    }

    @Composable
    fun StakesPill(bidValue: Int) {
        val bold = bidValue >= BOLD_BID
        val tone = if (bold) Red else InkSoft
        Box(
            Modifier
                .background(tone.copy(alpha = if (bold) 0.12f else 0.08f), RoundedCornerShape(999.dp))
                .border(1.dp, tone.copy(alpha = if (bold) 0.35f else 0.22f), RoundedCornerShape(999.dp))
                .padding(horizontal = 8.dp, vertical = 3.dp),
            contentAlignment = Alignment.Center,
        ) {
            SansTxt(stakesBadge(bidValue), size = 12, weight = FontWeight.W600, color = tone, spacing = 0.2f, maxLines = 1)
        }
    }

    @Composable
    fun ConfirmBidButton(bidValue: Int, modifier: Modifier = Modifier) {
        val bold = bidValue >= BOLD_BID
        Pressable(
            { bid(bidValue) },
            modifier.testTag("bid-confirm"),
            shape = RoundedCornerShape(6.dp),
            fill = if (bold) Red else Ink,
            border = if (bold) SealEdgeRed else SealEdgeInk,
        ) {
            Txt(
                "Bid $bidValue",
                Modifier.padding(horizontal = 12.dp, vertical = 6.dp),
                size = 15,
                weight = FontWeight.W600,
                color = PaperLight,
                maxLines = 1,
            )
        }
    }

    @Composable
    fun Context(modifier: Modifier, align: TextAlign) {
        if (align == TextAlign.Start) {
            Row(
                modifier,
                horizontalArrangement = Arrangement.spacedBy(7.dp),
                verticalAlignment = Alignment.CenterVertically,
            ) {
                Txt(label, size = if (short) 16 else 17, weight = FontWeight.W500, align = align, maxLines = 1, spacing = 0.2f)
                StakesPill(chosen)
            }
        } else {
            Column(
                modifier,
                horizontalAlignment = Alignment.CenterHorizontally,
                verticalArrangement = Arrangement.spacedBy(4.dp),
            ) {
                Txt(label, size = if (short) 15 else 16, weight = FontWeight.W500, align = align, maxLines = 1, spacing = 0.2f)
                StakesPill(chosen)
                if (picked) ConfirmBidButton(chosen)
            }
        }
    }

    Panel(modifier.width(panelWidth).testTag("bid-panel"), padding = padding, entering = true) {
        if (landscape) {
            // A phone on its side has little height over the hand: what's at stake stands beside the scale, and
            // Pass ends its last row.
            val side = 112.dp
            val columns = minOf(
                values.size + if (opening) 0 else 2,
                ((panelWidth - padding * 2 - side - 8.dp + BID_GAP) / (BID_MIN_WIDTH + BID_GAP)).toInt(),
            )
            Row(Modifier.fillMaxWidth(), verticalAlignment = Alignment.CenterVertically) {
                Column(Modifier.width(side), horizontalAlignment = Alignment.CenterHorizontally) {
                    Context(Modifier.fillMaxWidth(), TextAlign.Center)
                }
                Spacer(Modifier.width(8.dp))
                Column(Modifier.weight(1f), verticalArrangement = Arrangement.spacedBy(BID_GAP), horizontalAlignment = Alignment.CenterHorizontally) {
                    MatchScorePill(matchUs, matchThem, matchTarget, compact = true)
                    val rows = values.chunked(columns)
                    val passOwnRow = !opening && columns - rows.last().size < 2
                    rows.forEachIndexed { index, row ->
                        Row(Modifier.fillMaxWidth(), horizontalArrangement = Arrangement.spacedBy(BID_GAP), verticalAlignment = Alignment.CenterVertically) {
                            row.forEach { tile(it) }
                            val spare = columns - row.size
                            if (index == rows.lastIndex && !opening && !passOwnRow) {
                                // Pass ends the scale, no wider than three bids.
                                PassButton(pass, Modifier.weight(minOf(spare, 3).toFloat()).heightIn(min = rowHeight))
                                if (spare > 3) Spacer(Modifier.weight((spare - 3).toFloat()))
                            } else if (spare > 0) {
                                Spacer(Modifier.weight(spare.toFloat()))
                            }
                        }
                    }
                    if (passOwnRow) PassButton(pass, Modifier.fillMaxWidth().heightIn(min = rowHeight))
                }
            }
            return@Panel
        }
        // Upright: compact match pill, then a single header row (title + stakes on left, confirm/pass on right) over the tile grid.
        MatchScorePill(matchUs, matchThem, matchTarget, compact = true)
        Spacer(Modifier.size(if (short) 4.dp else 6.dp))
        Row(
            Modifier.fillMaxWidth(),
            horizontalArrangement = Arrangement.spacedBy(6.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            Context(Modifier.weight(1f), TextAlign.Start)
            if (picked) ConfirmBidButton(chosen)
            if (!opening) PassButton(pass, Modifier.widthIn(min = 64.dp))
        }
        Spacer(Modifier.size(if (short) 4.dp else 7.dp))
        values.chunked(7).forEach { row ->
            Row(Modifier.fillMaxWidth().padding(vertical = 2.dp), horizontalArrangement = Arrangement.spacedBy(BID_GAP)) {
                row.forEach { tile(it) }
                repeat(7 - row.size) { Spacer(Modifier.weight(1f)) }
            }
        }
    }
}

/** One step of the scale: a hand-cut paper tile with an ink foot that gets heavier as the bid gets bolder. */
@Composable
private fun RowScope.BidTile(value: Int, chosen: Boolean, doubles: Boolean, height: Dp, onClick: () -> Unit) {
    val heat = heat(value)
    val tone = tone(value)
    val safe = value < BOLD_BID
    val text = when {
        chosen -> PaperLight
        safe -> InkSoft
        else -> tone
    }
    val shape = RoundedCornerShape(topStart = 6.dp, topEnd = 8.dp, bottomEnd = 5.dp, bottomStart = 7.dp)
    Pressable(
        onClick,
        Modifier
            .weight(1f)
            .heightIn(min = height)
            .graphicsLayer { rotationZ = if (chosen) -3f else 0f }
            .drawBehind {
                // Where the stakes double: a brush mark in the gap before 20.
                if (doubles) {
                    val x = -BID_GAP.toPx() / 2
                    drawLine(Red.copy(alpha = 0.5f), Offset(x, size.height * 0.2f), Offset(x, size.height * 0.8f), 2.dp.toPx(), StrokeCap.Round)
                }
            }
            .semantics { selected = chosen; contentDescription = "Bid $value, ${stakes(value)}" }
            .testTag("bid-$value"),
        shape = shape,
        fill = if (chosen) (if (safe) Ink else tone) else PaperLight,
        border = if (chosen) Color.Transparent else tone.copy(alpha = 0.35f + heat * 0.3f),
    ) {
        Column(horizontalAlignment = Alignment.CenterHorizontally) {
            Txt("$value", size = if (height < 40.dp) 18 else 20, color = text, spacing = 0f, maxLines = 1)
            Box(
                Modifier
                    .padding(top = 1.dp)
                    .size(width = 18.dp, height = 1.5.dp + 3.5.dp * heat)
                    .background(text.copy(alpha = 0.55f), RoundedCornerShape(2.dp)),
            )
        }
    }
}

@Composable
private fun PassButton(onPass: () -> Unit, modifier: Modifier) {
    Pressable(
        onPass,
        modifier.defaultMinSize(minHeight = 44.dp).testTag("bid-pass"),
        shape = RoundedCornerShape(999.dp),
        border = Ink.copy(alpha = 0.45f),
    ) {
        Txt("Pass", Modifier.padding(horizontal = 12.dp), size = 20, spacing = 0.4f, maxLines = 1)
    }
}

private val PICK_W = 72.dp
private val PICK_H = 106.dp
private val PICK_GAP = 6.dp

/** How much the trump cards shrink, so that four of them fit across the screen and stop below a side seat's name. */
private fun pickScale(width: Dp, height: Dp, landscape: Boolean): Float {
    val across = (width - 24.dp - PICK_GAP * 3) / (PICK_W * 4)
    val down = when {
        !landscape -> (height * (1 - fanTopFromBottom(width, height)) - 372.dp) / PICK_H
        height <= SHORT_LANDSCAPE -> (height * SIDEWAYS_FAN_TOP - sidewaysPromptTop(height) - 30.dp) / PICK_H
        else -> 1f
    }
    return minOf(1f, across, down.coerceAtLeast(0.72f))
}

/** Four suit cards to choose from, dealt up from the table. */
@Composable
private fun TrumpPanel(modifier: Modifier, scale: Float, onSuit: (Suit) -> Unit) {
    Column(modifier, horizontalAlignment = Alignment.CenterHorizontally) {
        Txt("Choose trump", size = 22, opacity = 0.85f)
        Spacer(Modifier.size(8.dp))
        Row(horizontalArrangement = Arrangement.spacedBy(PICK_GAP)) {
            SUITS.forEachIndexed { index, suit ->
                val turn = remember { Animatable(1f) }
                val reduce = LocalReduceMotion.current
                LaunchedEffect(Unit) {
                    if (reduce) {
                        turn.snapTo(0f)
                    } else {
                        delay(index * 70L)
                        turn.animateTo(0f, tween(340))
                    }
                }
                Pressable(
                    { onSuit(suit) },
                    Modifier.size(width = PICK_W * scale, height = PICK_H * scale).testTag("trump-${suit.id}"),
                    shape = RoundedCornerShape(6.dp),
                    border = Color.Transparent,
                ) {
                    SuitCard(suit, turn.value, Modifier.fillMaxSize(), glyphSize = (42 * scale).toInt())
                }
            }
        }
    }
}

/** The chosen suit turns face down and goes up to its place in the score, where nobody else can see it. */
@Composable
private fun BoxScope.FlyingTrump(suit: Suit, cardScale: Float, width: Dp, height: Dp, promptTop: Dp?, onDone: () -> Unit) {
    val reduce = LocalReduceMotion.current
    val turn = remember { Animatable(0f) }
    val fly = remember { Animatable(0f) }
    LaunchedEffect(Unit) {
        if (!reduce) {
            turn.animateTo(1f, tween(280))
            fly.animateTo(1f, tween(420, easing = FastOutSlowInEasing))
        }
        onDone()
    }
    val pickW = PICK_W * cardScale
    val pickH = PICK_H * cardScale
    val startX = width / 2 - pickW / 2
    // Where the chosen card sat in the prompt: below its title.
    val startY = promptTop?.plus(20.dp) ?: (height * (1 - fanTopFromBottom(width, height)) - pickH)
    val endX = width - 12.dp - pickW * 0.65f
    val endY = 2.dp
    val p = fly.value
    SuitCard(
        suit,
        turn.value,
        Modifier
            .absoluteOffset(startX + (endX - startX) * p, startY + (endY - startY) * p)
            .size(width = pickW, height = pickH)
            .graphicsLayer {
                val shrink = 1f - p * 0.64f
                scaleX = shrink
                scaleY = shrink
            },
        glyphSize = (42 * cardScale).toInt(),
    )
}

/** The table stops: the card flips large in the middle, with ink bursting out behind it. */
@Composable
private fun BoxScope.TrumpRevealOverlay(reveal: TrumpReveal, width: Dp, height: Dp) {
    val reduce = LocalReduceMotion.current
    val thump = rememberThump()
    val wash = remember(reveal) { Animatable(0f) }
    val turn = remember(reveal) { Animatable(if (reduce) 0f else 1f) }
    val scale = remember(reveal) { Animatable(if (reduce) 1f else 0.3f) }
    var burst by remember(reveal) { mutableStateOf(reduce) }
    LaunchedEffect(reveal) {
        launch { wash.animateTo(1f, tween(220)) }
        if (reduce) return@LaunchedEffect
        scale.animateTo(1.1f, tween(420, easing = FastOutSlowInEasing))
        delay(120)
        turn.animateTo(0f, tween(360))
        burst = true
        thump()
        scale.animateTo(1f, tween(160))
    }
    Box(Modifier.fillMaxSize().background(PaperLight.copy(alpha = 0.72f * wash.value)))
    if (burst) InkBurst(reveal, 0.5f, 0.45f, Ink.copy(alpha = 0.88f))
    val cardHeight = minOf(height * 0.42f, 222.dp)
    Column(Modifier.align(Alignment.Center), horizontalAlignment = Alignment.CenterHorizontally) {
        SuitCard(
            reveal.suit,
            turn.value,
            Modifier.size(width = cardHeight * 0.68f, height = cardHeight).graphicsLayer {
                scaleX = scale.value
                scaleY = scale.value
            },
            glyphSize = (cardHeight.value * 0.42f).toInt(),
        )
        Spacer(Modifier.size(10.dp))
        Txt(reveal.shownBy, size = 19, opacity = 0.85f * wash.value, maxLines = 1)
    }
}

// --- results ---

/** A quiet wash over the table, and the result on it. Taps it doesn't take still reach what's underneath. */
@Composable
private fun BoxScope.ResultStage(height: Dp, content: @Composable () -> Unit) {
    val wash = remember { Animatable(0f) }
    LaunchedEffect(Unit) { wash.animateTo(1f, tween(240)) }
    Box(Modifier.fillMaxSize().background(PaperLight.copy(alpha = 0.76f * wash.value)))
    Column(
        // The padding is inside the scroller, which would otherwise cut the corners off a tilted seal.
        Modifier.align(Alignment.Center).heightIn(max = height * 0.94f).verticalScroll(rememberScrollState()).padding(horizontal = 18.dp, vertical = if (height < SHORT_RESULT) 12.dp else 24.dp),
        horizontalAlignment = Alignment.CenterHorizontally,
    ) { content() }
}

/** Between hands: a huge seal, what happened, the points flying up to the score, and the host's deal button or a waiting note. */
@Composable
private fun BoxScope.HandResultPanel(controller: GameController, width: Dp, height: Dp) {
    val model = controller.uiModel
    val result = controller.handResult
    // The verdict follows HandFinished on the socket. If it decides the match, MatchOver replaces this panel.
    var held by remember(model.handNumber) { mutableStateOf(true) }
    LaunchedEffect(model.handNumber) {
        delay(RESULT_HOLD_MS)
        held = false
    }
    val decided = model.matchUs >= model.matchTarget || model.matchThem >= model.matchTarget
    if (decided || (result == null && held)) return

    var dealing by remember(model.handNumber) { mutableStateOf(false) }
    val swing = if (result != null) model.handResults.lastOrNull() ?: 0 else 0
    var stamped by remember(model.handNumber) { mutableStateOf(false) }
    val rise = remember(model.handNumber) { Animatable(0f) }
    var deltaY by remember { mutableStateOf(0f) }
    val reduce = LocalReduceMotion.current
    LaunchedEffect(stamped) {
        if (stamped && !reduce) {
            delay(1_100)
            rise.animateTo(1f, tween(520, easing = FastOutSlowInEasing))
        }
    }
    val thump = rememberThump()

    if (stamped) InkBurst(model.handNumber, 0.5f, 0.42f, Red.copy(alpha = 0.8f), drops = 44, spread = 170.dp)
    ResultStage(height) {
        if (result != null) {
            val ours = result.bidder == 0 || result.bidder == 2
            val bidder = if (result.bidder == 0) "You" else model.seatNames?.getOrNull(result.bidder) ?: "They"
            val took = if (ours) model.score else model.theirScore
            Seal(
                if (result.made) "MADE" else "SET",
                Modifier.testTag("result-seal"),
                size = 56,
                horizontal = 24.dp,
                vertical = 10.dp,
                onLand = {
                    stamped = true
                    thump()
                },
            )
            Spacer(Modifier.size(16.dp))
            Txt("$bidder bid ${result.bid} and took $took", size = 22)
            Spacer(Modifier.size(10.dp))
            MatchScorePill(model.matchUs, model.matchThem, model.matchTarget)
            Spacer(Modifier.size(10.dp))
            // The points go to the bidding side, so a made bid by them is +1 to them, and a set one takes points from them.
            val size = kotlin.math.abs(swing)
            val delta = when {
                size == 0 -> "no change"
                else -> (if (result.made) "+$size" else "−$size") + if (ours) "" else " to them"
            }
            val density = LocalDensity.current.density
            Txt(
                delta,
                Modifier
                    .testTag("result-delta")
                    .onGloballyPositioned { deltaY = it.positionInRoot().y }
                    .graphicsLayer {
                        val p = rise.value
                        translationY = -(deltaY - 30f * density).coerceAtLeast(0f) * p
                        scaleX = 1f - p * 0.6f
                        scaleY = 1f - p * 0.6f
                        alpha = 1f - p
                    },
                size = 36,
                weight = FontWeight.W600,
                color = if (ours) Red else Ink,
            )
        } else {
            Txt("${model.score} – ${model.theirScore}", size = 36, weight = FontWeight.W500)
        }
        Spacer(Modifier.size(14.dp))
        when {
            dealing -> WaitingNote("dealing…")
            controller.isActingHost -> PaperButton(
                "Next hand",
                { dealing = true; controller.nextHand() },
                Modifier.testTag("next-hand"),
                fill = Red,
                color = PaperLight,
                size = 20,
            )
            else -> WaitingNote("waiting for the host to deal…")
        }
    }
}

@Composable
private fun WaitingNote(text: String) {
    Txt(text, Modifier.testTag("waiting-next"), size = 18, opacity = 0.6f, italic = true)
}

@OptIn(ExperimentalLayoutApi::class)
@Composable
private fun BoxScope.MatchOverPanel(controller: GameController, width: Dp, height: Dp) {
    val model = controller.uiModel
    val won = model.matchWinner == MatchSide.US
    val hands = controller.matchHands ?: model.handNumber
    if (won) {
        InkBurst("win-red", 0.5f, 0.38f, Red.copy(alpha = 0.85f), drops = 110, spread = 340.dp)
        InkBurst("win-left", 0.3f, 0.58f, Ink.copy(alpha = 0.75f), drops = 50, spread = 210.dp)
        InkBurst("win-right", 0.7f, 0.25f, Ink.copy(alpha = 0.75f), drops = 40, spread = 170.dp)
    }
    val members = model.seatMembers
    val thump = rememberThump()
    // A phone on its side has to fit all of this, down to the button, without scrolling.
    val tight = height < SHORT_RESULT
    ResultStage(height) {
        Column(Modifier.testTag("match-over"), horizontalAlignment = Alignment.CenterHorizontally) {
            // Our side of the table together.
            if (members != null && members.size == 4) {
                Row(horizontalArrangement = Arrangement.spacedBy(6.dp)) {
                    listOf(0, 2).forEach { seat ->
                        val profile = playerProfile(members[seat], model.members)
                        Box(Modifier.size(if (tight) 54.dp else 84.dp), contentAlignment = Alignment.Center) {
                            BrushedEnso(won)
                            if (profile.isBot) {
                                BasicText(profile.avatar, style = TextStyle(fontSize = (if (tight) 21 else 32).sp, color = Color.Black))
                            } else {
                                Txt(profile.avatar, size = if (tight) 20 else 30, weight = FontWeight.W600, color = accentColor(profile.accent), spacing = 0f)
                            }
                        }
                    }
                }
                Spacer(Modifier.size(if (tight) 2.dp else 10.dp))
            }
            Txt(if (won) "You win the match" else "Match lost", size = if (tight) 30 else 42, weight = FontWeight.W500)
            Spacer(Modifier.size(if (tight) 4.dp else 10.dp))
            Seal("${fmtScore(model.matchUs)} – ${fmtScore(model.matchThem)}", size = if (tight) 25 else 34, horizontal = if (tight) 14.dp else 18.dp, vertical = if (tight) 4.dp else 7.dp, onLand = thump)
            Spacer(Modifier.size(if (tight) 2.dp else 6.dp))
            Txt("first to ${model.matchTarget}", size = if (tight) 15 else 17, opacity = 0.7f)
            // Hand-by-hand chips only when we saw every hand: a mid-match reconnect starts the tally over.
            if (model.handResults.size == hands && hands > 0) {
                Spacer(Modifier.size(if (tight) 5.dp else 12.dp))
                FlowRow(horizontalArrangement = Arrangement.spacedBy(6.dp, Alignment.CenterHorizontally), verticalArrangement = Arrangement.spacedBy(6.dp)) {
                    model.handResults.forEach { swing -> HandChip(swing) }
                }
            }
            var claimedName by remember { mutableStateOf<String?>(null) }
            if (claimedName != null) {
                Spacer(Modifier.size(if (tight) 6.dp else 10.dp))
                Txt("Saved as $claimedName — you're on Standings!", size = 15, color = Green, italic = true)
            } else if (controller.isUnnamed) {
                Spacer(Modifier.size(if (tight) 6.dp else 12.dp))
                Box(Modifier.widthIn(max = 310.dp).fillMaxWidth()) {
                    InlineNameClaimRow("Your name for Standings") { claimed ->
                        claimedName = claimed
                        controller.claimPlayerName(claimed, refreshStandings = false)
                    }
                }
            }
            Spacer(Modifier.size(if (tight) 7.dp else 16.dp))
            PaperButton("Back to home", { controller.goHome() }, Modifier.testTag("match-home"), fill = Red, color = PaperLight, size = 20)
        }
    }
}

@Composable
private fun HandChip(swing: Int) {
    val tone = if (swing > 0) Color(0xFF3F6F3F) else Red
    Box(Modifier.border(1.dp, tone.copy(alpha = 0.5f), RoundedCornerShape(999.dp)).padding(horizontal = 9.dp, vertical = 3.dp)) {
        SansTxt(if (swing > 0) "+$swing" else "−${-swing}", size = 13, weight = FontWeight.W600, color = tone)
    }
}

@OptIn(ExperimentalLayoutApi::class)
@Composable
private fun AbandonPanel(name: String, controller: GameController, modifier: Modifier) {
    Panel(modifier, fill = PaperLight, padding = 14.dp, entering = true) {
        Txt("$name abandoned the match.", size = 19, opacity = 0.85f)
        Spacer(Modifier.size(10.dp))
        // Side by side when they both fit, and one over the other on a narrow phone.
        FlowRow(horizontalArrangement = Arrangement.spacedBy(8.dp, Alignment.CenterHorizontally), verticalArrangement = Arrangement.spacedBy(8.dp)) {
            PaperButton("Replace with a bot", { controller.resolveAbandon(AbandonChoice.REPLACE) }, Modifier.testTag("abandon-replace"), size = 17, horizontal = 10.dp)
            PaperButton("End the match", { controller.resolveAbandon(AbandonChoice.CLOSE) }, Modifier.testTag("abandon-close"), size = 17, color = Red, horizontal = 10.dp)
        }
    }
}

// --- table notes (none of these take touches) ---

@Composable
private fun MomentBanner(title: String, detail: String, modifier: Modifier) {
    val ours = title.startsWith("You take")
    if (detail.isEmpty()) {
        // `#trick-outcome`
        val shape = RoundedCornerShape(999.dp)
        Box(
            modifier
                .entrance()
                .background(PaperLight.copy(alpha = 0.98f), shape)
                .border(1.dp, (if (ours) Green else Ink).copy(alpha = 0.5f), shape)
                .padding(horizontal = 14.dp, vertical = 7.dp),
        ) {
            Txt(title, size = 17, weight = FontWeight.W600, color = if (ours) Green else Ink, maxLines = 1)
        }
    } else {
        // `#table-moment`
        val shape = RoundedCornerShape(14.dp)
        Column(
            modifier
                .entrance()
                .widthIn(max = 300.dp)
                .background(PaperLight.copy(alpha = 0.97f), shape)
                .border(1.dp, Gold.copy(alpha = 0.5f), shape)
                .padding(horizontal = 18.dp, vertical = 9.dp),
            horizontalAlignment = Alignment.CenterHorizontally,
        ) {
            Txt(title.uppercase(), size = 16, weight = FontWeight.W600, spacing = 1.4f)
            Txt(detail, size = 14, opacity = 0.72f)
        }
    }
}

private val NOTE_WIDTH = 88.dp
private val NOTE_HEIGHT = 42.dp
private val NOTE_GAP = 5.dp

/**
 * A bid is a seal that thumps down by its player, and a pass stays quiet. Other players' calls sit beside the
 * ring, on the table's side, as on the web. Nothing else is there during an auction, and on a short phone the
 * prompt comes up to just below the name.
 */
@Composable
private fun BidNoteAt(text: String, spot: Spot, seat: Int, landscape: Boolean, screenWidth: Dp, screenHeight: Dp, insetLeft: Dp, insetRight: Dp, onLand: () -> Unit) {
    val ring = if (landscape) LANDSCAPE_RING else PORTRAIT_RING
    val centre = seatCentre(spot, ring, screenWidth, insetLeft, insetRight)
    val (x, y) = when {
        seat == 0 && landscape -> spot.x.dp - NOTE_WIDTH / 2 to spot.y.dp - 4.dp
        // Just above the fan, where our own bid panel was.
        seat == 0 -> spot.x.dp - NOTE_WIDTH / 2 to screenHeight * (1 - fanTopFromBottom(screenWidth, screenHeight)) - NOTE_HEIGHT + 4.dp
        // The right seat's call faces the table. The partner's sits left of their ring, their name being right of it.
        seat == 1 || seat == 2 -> centre - ring / 2 - NOTE_GAP - NOTE_WIDTH to spot.y.dp - NOTE_HEIGHT / 2
        else -> centre + ring / 2 + NOTE_GAP to spot.y.dp - NOTE_HEIGHT / 2
    }
    Box(
        Modifier.absoluteOffset(x, y).size(NOTE_WIDTH, NOTE_HEIGHT).testTag("bid-note-$seat"),
        contentAlignment = when (seat) {
            0 -> Alignment.Center
            1, 2 -> Alignment.CenterEnd
            else -> Alignment.CenterStart
        },
    ) {
        if (text == "Pass") {
            Txt("Pass", size = 17, weight = FontWeight.W600, color = PassBrown, maxLines = 1)
        } else {
            Seal(text, size = 20, horizontal = 9.dp, vertical = 4.dp, onLand = onLand)
        }
    }
}

@Composable
private fun EmoteBubble(emote: String, spot: Spot, seat: Int) {
    val glyph = EMOTES.firstOrNull { it.first == emote }?.second ?: emote
    val progress = remember { Animatable(0f) }
    LaunchedEffect(Unit) { progress.animateTo(1f, tween(2_400, easing = LinearEasing)) }
    val size = 64.dp
    // `emote-float`: pops in, holds, then drifts up and fades.
    Box(
        Modifier
            .absoluteOffset(
                (spot.x.dp - size / 2).coerceAtLeast(0.dp),
                spot.y.dp - size / 2 - if (seat == 0) 0.dp else 26.dp,
            )
            .size(size)
            .graphicsLayer {
                val p = progress.value
                alpha = when {
                    p < 0.12f -> p / 0.12f
                    p < 0.72f -> 1f
                    else -> 1f - (p - 0.72f) / 0.28f
                }
                val scale = if (p < 0.12f) 0.4f + p / 0.12f * 0.78f else if (p < 0.22f) 1.18f - (p - 0.12f) / 0.1f * 0.18f else 1f
                scaleX = scale
                scaleY = scale
                translationY = -density * 48f * (if (p > 0.22f) (p - 0.22f) / 0.78f else 0f)
            },
        contentAlignment = Alignment.Center,
    ) {
        BasicText(glyph, style = TextStyle(fontSize = 34.sp, color = Color.Black))
    }
}
