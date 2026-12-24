package dev.synth.app.ui

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.FastOutSlowInEasing
import androidx.compose.animation.core.LinearEasing
import androidx.compose.animation.core.RepeatMode
import androidx.compose.animation.core.animateFloat
import androidx.compose.animation.core.animateFloatAsState
import androidx.compose.animation.core.infiniteRepeatable
import androidx.compose.animation.core.rememberInfiniteTransition
import androidx.compose.animation.core.tween
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.Image
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.gestures.detectTapGestures
import androidx.compose.ui.input.pointer.pointerInput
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
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.widthIn
import androidx.compose.foundation.layout.windowInsetsPadding
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.BasicText
import androidx.compose.foundation.verticalScroll
import androidx.compose.ui.draw.clip
import androidx.compose.ui.draw.drawWithContent
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.BlendMode
import androidx.compose.ui.graphics.CompositingStrategy
import androidx.compose.ui.graphics.Path
import androidx.compose.ui.graphics.PathEffect
import androidx.compose.ui.graphics.Shadow
import androidx.compose.ui.graphics.drawscope.rotate
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.res.painterResource
import dev.synth.app.R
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
import androidx.compose.ui.semantics.onClick
import androidx.compose.ui.semantics.selected
import androidx.compose.ui.semantics.traversalIndex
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
import dev.synth.core.MatchStandingsCardData
import dev.synth.core.PendingRequest
import dev.synth.core.PlayerProfile
import dev.synth.core.SUITS
import dev.synth.core.StandingsRow
import dev.synth.core.bustReasonNote
import dev.synth.core.countHumanMembers
import dev.synth.core.isMatchDecided
import dev.synth.core.matchPointsEarned
import dev.synth.core.matchStandingsCard
import dev.synth.core.matchWinBonus
import dev.synth.core.Suit
import dev.synth.core.playerProfile
import dev.synth.core.spokenEmote
import dev.synth.core.spokenSeat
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
private const val LEAVE_ARM_READER_MS = 20_000L
private const val READER_RESULT_SECONDS = 20
private const val RESULT_HOLD_MS = 700L
private val SHORT_LANDSCAPE = 550.dp  // seatSpots' and the table's short landscape: a phone on its side
private val SHORT_PORTRAIT = 700.dp   // below this, the prompts run out of room between the side seats and the fan
private val SHORT_RESULT = 420.dp     // below this, a phone on its side, the result panels tighten up to fit
private val TINY_PORTRAIT = 600.dp    // below this, the bids have to get flatter still to leave the side seats showing
private val BID_MIN_WIDTH = 36.dp     // the narrowest a bid button gets
private val BID_NARROWEST = 32.dp     // and in the upright layout, where seven of them span the narrowest phone
private val BID_SIDEWAYS = 540.dp     // a landscape window narrower than this has no room for the stakes beside the bids
private val BID_LOWEST = 120.dp       // the bids never get flatter than this: they scroll
private val BID_ONE_ROW = 760.dp      // a landscape screen this wide has room for every bid on one row
private const val SIDEWAYS_FAN_TOP = 0.74f // a phone on its side: where the fan starts, as a fraction of the height
private val HANDLE_CLEARANCE = 16.dp  // below a tablet's window handle
private val PORTRAIT_RING = 66.dp
private val LANDSCAPE_RING = 52.dp

// A text presentation selector keeps the suits in ink rather than emoji colours.
internal val Suit.glyph: String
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
private fun seatSpots(width: Float, height: Float, top: Float): List<Spot> {
    val l = TableBridge.layout(width, height, top)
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
internal fun PlayOverlay(controller: GameController, helpOpen: Boolean = false, onHelp: () -> Unit = {}) {
    BoxWithConstraints(Modifier.fillMaxSize()) {
        val (width, height) = sizeNow()
        val landscape = width > height
        val model = controller.uiModel
        val pending = model.pendingRequest
        // Only the cutout: the app is immersive, and the default theme's hidden action bar reports hidden
        // bars as 158px/68px through the safe-drawing insets, which would push the HUD into the seats.
        val inset = WindowInsets.displayCutout.asPaddingValues()
        // A tablet draws its window handle at the top centre, over the score. The score only has to clear
        // the handle itself: dropping it the caption bar's full height would push it into the partner's seat.
        val handle = if (WindowInsets.captionBar.asPaddingValues().calculateTopPadding() > 0.dp) HANDLE_CLEARANCE else 0.dp
        val aboveScore = (inset.calculateTopPadding() + handle).value
        val spots = remember(width, height, aboveScore) { seatSpots(width.value, height.value, aboveScore) }
        LaunchedEffect(aboveScore) { controller.keepFreeAboveScore(aboveScore) }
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

        val insetLeft = inset.calculateLeftPadding(LayoutDirection.Ltr)
        val insetRight = inset.calculateRightPadding(LayoutDirection.Ltr)
        val safe = Modifier.fillMaxSize().windowInsetsPadding(WindowInsets.displayCutout)

        Box(Modifier.fillMaxSize().behind(popover != Popover.NONE)) {
        if (!showingResult && model.hand.size + model.playedCards.size > 0) {
            val partner = spots[2].y.dp + (if (landscape) LANDSCAPE_RING else PORTRAIT_RING) / 2
            TableReader(controller, width, height, tableTop = partner, tableBottom = height * (if (landscape) SIDEWAYS_FAN_TOP else 1 - fanTopFromBottom(width, height)))
        }
        // A result card covers the middle of the table, so the names would only peek out around it.
        if (!showingResult) {
            for (seat in 1..3) {
                SeatMarker(controller, seat, spots[seat], landscape, width, insetLeft, insetRight)
            }
        }
        val hudAlpha by animateFloatAsState(
            targetValue = if (model.phase == GamePhase.FINISHED) 0f else 1f,
            animationSpec = tween(360, easing = FastOutSlowInEasing),
            label = "hud-fade",
        )
        if (hudAlpha > 0.01f) {
            Box(safe.alpha(hudAlpha)) {
                TopBar(model, landscape, width < 360.dp, Modifier.align(Alignment.TopCenter).padding(top = handle), menuOpen = popover == Popover.MENU || helpOpen, onMenu = { toggle(Popover.MENU) })
                BottomBar(controller, landscape, Modifier.align(Alignment.BottomCenter), sortOpen = popover == Popover.SORT, emoteOpen = popover == Popover.EMOTE, onSort = { toggle(Popover.SORT) }, onEmote = { toggle(Popover.EMOTE) })
            }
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
        controller.playHint?.takeIf { model.phase == GamePhase.PLAYING }?.let { hint ->
            val hintPlace = if (promptTop != null) {
                Modifier.align(Alignment.TopCenter).padding(top = promptTop)
            } else {
                Modifier.align(Alignment.BottomCenter).padding(
                    bottom = height * fanTopFromBottom(width, height) + if (controller.canExpose) 52.dp else 8.dp
                )
            }
            Box(
                hintPlace
                    .unread()
                    .testTag("play-hint")
                    .background(Ink.copy(alpha = 0.9f), RoundedCornerShape(999.dp))
                    .padding(horizontal = 14.dp, vertical = 5.dp),
            ) {
                SansTxt(hint, size = 14, weight = FontWeight.W500, color = PaperLight, maxLines = 1)
            }
        }
        // A small split-screen window can be wider than tall and still too narrow for the sideways bids. The upright
        // ones go there from below the score down to the fan, over the seats, and scroll if need be.
        val cramped = landscape && width < BID_SIDEWAYS
        val crampedTop = 78.dp
        when (pending) {
            is PendingRequest.Bid -> BidPanel(
                minBid = pending.minBid,
                opening = model.bidsPlaced == 0,
                holder = model.highBidder?.takeIf { it != 0 }?.let { model.seatNames?.getOrNull(it) },
                matchUs = model.matchUs,
                matchThem = model.matchThem,
                matchTarget = model.matchTarget,
                landscape = landscape && !cramped,
                score = !cramped,  // the one at the top still shows, and there's no room to say it twice
                rowHeight = when {
                    landscape -> if (width < BID_ONE_ROW) 40.dp else 42.dp
                    height < TINY_PORTRAIT -> 34.dp
                    height < SHORT_PORTRAIT -> 40.dp
                    else -> 42.dp
                },
                modifier = if (cramped) Modifier.align(Alignment.TopCenter).padding(top = crampedTop) else promptPlace,
                maxWidth = width,
                maxHeight = when {
                    cramped -> height * SIDEWAYS_FAN_TOP - crampedTop
                    promptTop != null -> height - promptTop - 8.dp
                    else -> height * (1 - fanTopFromBottom(width, height)) - 8.dp
                }.coerceAtLeast(BID_LOWEST),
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
                // In a cramped window all of them would: the prompt covers the seats.
                if ((note.seat != 0 || pending == null) && !(cramped && pending != null)) {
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
        }

        if (popover != Popover.NONE) {
            ClosesOnBack { popover = Popover.NONE }
            val source = remember { MutableInteractionSource() }
            Box(Modifier.fillMaxSize().semantics { contentDescription = "Close"; traversalIndex = 1f }.clickable(source, indication = null) { popover = Popover.NONE })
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
private fun TopBar(model: GameModel, landscape: Boolean, narrow: Boolean, modifier: Modifier, menuOpen: Boolean, onMenu: () -> Unit) {
    val compact = landscape || narrow
    Row(modifier.fillMaxWidth().padding(horizontal = if (narrow) 8.dp else 12.dp, vertical = 6.dp), verticalAlignment = Alignment.Top) {
        if (landscape) {
            // A landscape table seats the partner high up in the top centre, so the score moves over beside the menu.
            RoundButton(onMenu, "Menu", "menu", menuOpen) { MenuIcon() }
            Spacer(Modifier.size(10.dp))
            ScoreBoard(model, compact)
            Spacer(Modifier.weight(1f))
            Contract(model)
        } else {
            Box(Modifier.weight(1f), contentAlignment = Alignment.CenterStart) {
                RoundButton(onMenu, "Menu", "menu", menuOpen) { MenuIcon() }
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
        bid == null -> "${model.score} to ${model.theirScore} this hand"
        ours && ourClinched -> "you made your bid with ${model.score}"
        !ours && ourClinched -> "you set their bid with ${model.score}"
        ours -> "you ${model.score} of $ourGoal, them ${model.theirScore} of $theirGoal"
        else -> "you ${model.score} of $ourGoal to set, them ${model.theirScore} of $theirGoal"
    }
    val numSize = if (compact) 12 else 13
    val goalSize = if (compact) 10 else 11
    val barWidth = if (compact) 84.dp else 104.dp
    Column(
        Modifier.readAs("Match ${model.matchUs} to ${model.matchThem}, first to ${model.matchTarget}. $words"),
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
        Modifier.testTag("contract").readAs("Bid $bid, $whose. $trumpWords"),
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

/** Seconds left until [deadline], ticking. */
@Composable
private fun secondsLeft(deadline: Long?): Int? {
    if (deadline == null) return null
    var now by remember(deadline) { mutableLongStateOf(System.currentTimeMillis()) }
    LaunchedEffect(deadline) {
        while (now < deadline) {
            delay(250)
            now = System.currentTimeMillis()
        }
    }
    return ((deadline - now + 999) / 1000).toInt().coerceAtLeast(0)
}

/** The same, for the last TURN_CLOCK_SECONDS only: null before then. */
@Composable
private fun turnClock(deadline: Long?): Int? = secondsLeft(deadline)?.takeIf { it <= TURN_CLOCK_SECONDS }

private fun turnWord(phase: GamePhase): String = when (phase) {
    GamePhase.BIDDING -> "bidding"
    GamePhase.CHOOSING_TRUMP -> "choosing trump"
    else -> "playing"
}

/** The tools for the hand either side of whose turn it is. The result cards speak for themselves, so the turn is quiet then. */
@Composable
private fun BottomBar(controller: GameController, landscape: Boolean, modifier: Modifier, sortOpen: Boolean, emoteOpen: Boolean, onSort: () -> Unit, onEmote: () -> Unit) {
    val model = controller.uiModel
    val pending = model.pendingRequest
    val clock = if (pending != null) turnClock(controller.turnDeadline) else null
    // Bids and trump have a panel to say it's our turn, so this says it only beside the last seconds.
    val yourTurn = pending is PendingRequest.Play || clock != null
    val turn = model.activePlayer
    LaunchedEffect(clock != null) {
        if (clock != null && clock > 1) controller.say("$clock seconds left.")
    }
    val status = when {
        clock != null && pending is PendingRequest.Bid -> "Your turn to bid"
        clock != null && pending is PendingRequest.Trump -> "Choose trump"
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
                RoundButton(onSort, "Sort your hand", "sort", sortOpen) { SortIcon() }
            }
        }
        // In landscape the fan comes down to here, so the words keep beside it.
        Box(Modifier.weight(1f).padding(horizontal = 8.dp), contentAlignment = if (landscape) Alignment.CenterStart else Alignment.Center) {
            if (status.isNotEmpty()) {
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
                RoundButton(onEmote, "Send a reaction", "emote", emoteOpen) { BasicText("🙂", Modifier.wordless(), style = TextStyle(fontSize = 20.sp, color = Color.Black)) }
            }
        }
    }
}

@Composable
private fun RoundButton(onClick: () -> Unit, description: String, tag: String, open: Boolean, content: @Composable BoxScope.() -> Unit) {
    Pressable(
        onClick,
        Modifier.size(44.dp).testTag(tag).semantics { contentDescription = description }.readAfter(open),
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
        Row(
            Modifier.fillMaxWidth().readFirst().readAs("Tricks, you ${model.tricks}, them ${model.theirTricks}").padding(horizontal = 4.dp, vertical = 6.dp),
            horizontalArrangement = Arrangement.SpaceBetween,
        ) {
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
            enabled = !controller.phoneRemovesMotion,
            border = Ink.copy(alpha = 0.3f),
        ) {
            val state = if (controller.phoneRemovesMotion) "on (phone)" else if (controller.reduceMotion) "on" else "off"
            Txt("Reduced motion: $state", size = 16, maxLines = 1)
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
    val profile = playerProfile(member, model.members, model.names)
    val active = model.activePlayer == seat
    val ring = if (landscape) LANDSCAPE_RING else PORTRAIT_RING
    val cx = seatCentre(spot, ring, screenWidth, insetLeft, insetRight)
    val top = spot.y.dp - ring / 2

    Box(
        Modifier
            .absoluteOffset(cx - ring / 2, top)
            .size(ring)
            .readAs(
                listOfNotNull(
                    profile.displayName,
                    spokenSeat(seat),
                    turnWord(model.phase).takeIf { active && model.phase != GamePhase.HAND_FINISHED },
                    controller.bidNotes.firstOrNull { it.seat == seat }?.text?.let { if (it == "Pass") "passed" else "bid $it" },
                ).joinToString(", "),
            )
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
    // Upright, the trump card is on the same line, in the corner.
    val corner = if (!landscape && model.finalBid != null) 60.dp else 8.dp
    val nameWidth = if (partner) (screenWidth - insetRight - corner - beside).coerceAtMost(180.dp) else if (landscape) 72.dp else 96.dp
    val nameX = if (partner) beside else cx.coerceIn(insetLeft + nameWidth / 2, screenWidth - insetRight - nameWidth / 2) - nameWidth / 2
    Txt(
        profile.displayName,
        Modifier.absoluteOffset(nameX, if (partner) centreY - 20.dp else top + ring + 4.dp).width(nameWidth).unread(),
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
            Modifier.absoluteOffset(nameX, centreY + 2.dp).width(nameWidth).unread(),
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
                Modifier.absoluteOffset(cx - ring / 2 - 8.dp - turnWidth, centreY - 10.dp).width(turnWidth).unread()
            } else {
                Modifier.absoluteOffset(nameX, top + ring + if (landscape) 21.dp else 23.dp).width(nameWidth).unread()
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
        Initial(profile.avatar, if (landscape) LANDSCAPE_RING else PORTRAIT_RING, size = if (landscape) 18 else 21, color = accentColor(profile.accent), modifier = modifier)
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
    val reader = LocalReader.current
    LaunchedEffect(armed) {
        if (armed) {
            delay(if (reader) LEAVE_ARM_READER_MS else LEAVE_ARM_MS)
            armed = false
        }
    }
    val model = controller.uiModel
    val confirmText = if (model.matchTarget - model.matchUs == 1) "1 from win — abandon?" else "abandon the match?"
    // One button that changes, so a screen reader stays on it.
    Chip(
        if (armed) confirmText else "leave match",
        {
            if (armed) controller.leaveMatch() else controller.say("$confirmText Press again to leave.")
            armed = !armed
        },
        Modifier.testTag(if (armed) "leave-confirm" else "leave-match"),
        color = if (armed) Red else Ink,
        armed = armed,
    )
}

@Composable
private fun EmoteStrip(controller: GameController, close: () -> Unit) {
    Row {
        EMOTES.forEachIndexed { index, (id, glyph) ->
            Pressable(
                { controller.sendEmote(id); close() },
                Modifier.size(40.dp).testTag("emote-$id").semantics { contentDescription = spokenEmote(id) }
                    .then(if (index == 0) Modifier.readFirst() else Modifier),
                shape = RoundedCornerShape(50),
                border = Color.Transparent,
            ) {
                BasicText(glyph, Modifier.wordless(), style = TextStyle(fontSize = 21.sp, color = Color.Black))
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
        ArrangeTile("♠\uFE0E♥\uFE0E", "suit", "Sort by suit", selected == ArrangementPreset.SUIT, true, "arrange-suit", Modifier.readFirst()) { choose(ArrangementPreset.SUIT) }
        ArrangeTile("J→7", "strength", "Sort by strength", selected == ArrangementPreset.STRENGTH, true, "arrange-strength") { choose(ArrangementPreset.STRENGTH) }
        ArrangeTile(trump?.glyph ?: "✦", "trump", "Trump first", selected == ArrangementPreset.TRUMP, trump != null, "arrange-trump") { choose(ArrangementPreset.TRUMP) }
        ArrangeTile("↺", "deal", "As dealt", selected == ArrangementPreset.DEAL, true, "arrange-deal") { choose(ArrangementPreset.DEAL) }
    }
}

@Composable
private fun ArrangeTile(
    glyph: String,
    label: String,
    words: String,
    selected: Boolean,
    enabled: Boolean,
    tag: String,
    modifier: Modifier = Modifier,
    onClick: () -> Unit,
) {
    Pressable(
        onClick,
        modifier.size(width = 56.dp, height = 46.dp).testTag(tag).semantics { this.selected = selected; contentDescription = words },
        enabled = enabled,
        shape = RoundedCornerShape(9.dp),
        fill = if (selected) Color(0xFFE7CEA9).copy(alpha = 0.8f) else PaperLight.copy(alpha = 0.72f),
        border = Color(0xFF5B392A).copy(alpha = if (selected) 0.52f else 0.25f),
    ) {
        Column(Modifier.wordless(), horizontalAlignment = Alignment.CenterHorizontally) {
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
    winBonus: Int? = null,
    modifier: Modifier = Modifier,
) {
    val pointsLeft = matchTarget - matchUs
    val oppOnBrink = matchTarget > 0 && matchThem <= -(matchTarget - 1)
    val usOnBrink = matchTarget > 0 && matchUs <= -(matchTarget - 1)
    val bonus = if (winBonus != null && winBonus > 0) " (+$winBonus pts)" else ""
    val labelSize = if (compact) 11 else 12
    val scoreSize = if (compact) 12 else 13
    Row(
        modifier
            .readAs("The match: you $matchUs, them $matchThem, first to $matchTarget$bonus")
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
        when {
            pointsLeft == 1 -> SansTxt("1 to win$bonus", size = labelSize, weight = FontWeight.W600, color = Red, maxLines = 1)
            oppOnBrink -> SansTxt("Set to win$bonus", size = labelSize, weight = FontWeight.W600, color = Red, maxLines = 1)
            usOnBrink -> SansTxt("On the brink", size = labelSize, weight = FontWeight.W600, color = Red, maxLines = 1)
            winBonus != null && winBonus > 0 -> SansTxt("±$matchTarget · +$winBonus pts", size = labelSize, weight = FontWeight.W500, color = InkSoft, maxLines = 1)
            else -> SansTxt("±$matchTarget", size = labelSize, weight = FontWeight.W500, color = InkSoft, maxLines = 1)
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
    score: Boolean,
    rowHeight: Dp,
    modifier: Modifier,
    maxWidth: Dp,
    maxHeight: Dp,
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

    Panel(modifier.width(panelWidth).heightIn(max = maxHeight).testTag("bid-panel"), padding = padding, entering = true) {
      Column(Modifier.verticalScroll(rememberScrollState()), horizontalAlignment = Alignment.CenterHorizontally) {
        if (landscape) {
            // A phone on its side has little height over the hand: what's at stake stands beside the scale, and
            // Pass ends its last row.
            val side = 112.dp
            val columns = minOf(
                values.size + if (opening) 0 else 2,
                ((panelWidth - padding * 2 - side - 8.dp + BID_GAP) / (BID_MIN_WIDTH + BID_GAP)).toInt(),
            ).coerceAtLeast(1)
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
            return@Column
        }
        // Upright: compact match pill, then a single header row (title + stakes on left, confirm/pass on right) over the tile grid.
        if (score) {
            MatchScorePill(matchUs, matchThem, matchTarget, compact = true)
            Spacer(Modifier.size(if (short) 4.dp else 6.dp))
        }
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
        val perRow = ((panelWidth - padding * 2 + BID_GAP) / (BID_NARROWEST + BID_GAP)).toInt().coerceIn(1, 7)
        values.chunked(perRow).forEach { row ->
            Row(Modifier.fillMaxWidth().padding(vertical = 2.dp), horizontalArrangement = Arrangement.spacedBy(BID_GAP)) {
                row.forEach { tile(it) }
                repeat(perRow - row.size) { Spacer(Modifier.weight(1f)) }
            }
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
            .semantics {
                selected = chosen
                contentDescription = "Bid $value, ${stakes(value)}"
                onClick(if (chosen) "bid $value" else "pick", action = null)
            }
            .testTag("bid-$value"),
        shape = shape,
        fill = if (chosen) (if (safe) Ink else tone) else PaperLight,
        border = if (chosen) Color.Transparent else tone.copy(alpha = 0.35f + heat * 0.3f),
    ) {
        Column(Modifier.wordless(), horizontalAlignment = Alignment.CenterHorizontally) {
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
                    Modifier.size(width = PICK_W * scale, height = PICK_H * scale).testTag("trump-${suit.id}").semantics { contentDescription = suit.id.replaceFirstChar(Char::uppercase) },
                    shape = RoundedCornerShape(6.dp),
                    border = Color.Transparent,
                ) {
                    SuitCard(suit, turn.value, Modifier.fillMaxSize().wordless(), glyphSize = (42 * scale).toInt())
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
        Txt(reveal.shownBy, Modifier.unread(), size = 19, opacity = 0.85f * wash.value, maxLines = 1)
    }
}

// --- results ---

private val RESULT_BESIDE = 540.dp    // a short window this wide has the match result's medallion beside the words, not above
private val RESULT_LOWEST = 300.dp    // the match result never gets flatter than this: it scrolls
private val MEDALLION = 256.dp

/**
 * A quiet wash over the table, and the result on it, which gets the height there is before it has to scroll. Taps it
 * doesn't take still reach what's underneath.
 */
@Composable
private fun BoxScope.ResultStage(height: Dp, fullWash: Boolean = false, tight: Boolean = height < SHORT_RESULT, content: @Composable (room: Dp) -> Unit) {
    val reduce = LocalReduceMotion.current
    val wash = remember(fullWash) { Animatable(if (reduce) 1f else 0f) }
    LaunchedEffect(fullWash, reduce) {
        if (!reduce) {
            wash.animateTo(1f, tween(if (fullWash) 480 else 240, easing = FastOutSlowInEasing))
        }
    }
    val density = LocalDensity.current.density
    val targetAlpha = if (fullWash) 0.96f else 0.76f
    val tallest = height * 0.94f
    val margin = if (tight) 12.dp else 24.dp
    Box(Modifier.fillMaxSize().background(PaperLight.copy(alpha = targetAlpha * wash.value)))
    Column(
        // The padding is inside the scroller, which would otherwise cut the corners off a tilted seal.
        Modifier
            .align(Alignment.Center)
            .heightIn(max = tallest)
            .graphicsLayer {
                if (fullWash && !reduce) {
                    alpha = wash.value
                    translationY = (1f - wash.value) * 16f * density
                }
            }
            .verticalScroll(rememberScrollState())
            .padding(horizontal = 18.dp, vertical = margin),
        horizontalAlignment = Alignment.CenterHorizontally,
    ) { content(tallest - margin * 2) }
}

/** Between hands: a huge seal, what happened, the points flying up to the score, and the host's deal button or a waiting note. */
@Composable
private fun BoxScope.HandResultPanel(controller: GameController, width: Dp, height: Dp) {
    val model = controller.uiModel
    val result = controller.handResult
    // The verdict follows HandFinished on the socket. If it decides the match, MatchOver replaces this panel;
    // if the server keeps the match running (e.g. an older server without -target bust), held expires and shows the hand result.
    var held by remember(model.handNumber) { mutableStateOf(true) }
    LaunchedEffect(model.handNumber) {
        delay(RESULT_HOLD_MS)
        held = false
    }
    val decided = isMatchDecided(model.matchUs, model.matchThem, model.matchTarget)
    if ((decided || result == null) && held) return

    val humans = countHumanMembers(model.members)
    val winBonus = matchWinBonus(model.matchTarget, humans)
    // Longer when the result has to be heard first.
    val initialCountdown = if (LocalReader.current) READER_RESULT_SECONDS else if (humans <= 1) 5 else 8
    var dealing by remember(model.handNumber) { mutableStateOf(false) }
    var secondsLeft by remember(model.handNumber) { mutableStateOf(initialCountdown) }
    val abandonShowing = controller.abandonedName != null
    LaunchedEffect(model.handNumber, controller.isActingHost, dealing, abandonShowing) {
        if (!controller.isActingHost || dealing || abandonShowing) return@LaunchedEffect
        while (secondsLeft > 0) {
            delay(1_000)
            secondsLeft -= 1
            // The server deals by itself at its own deadline: never leave it for that.
            if (controller.dealDeadline?.let { it - System.currentTimeMillis() <= 1_000 } == true) secondsLeft = 0
        }
        if (!dealing && controller.isActingHost && controller.abandonedName == null) {
            dealing = true
            controller.nextHand()
        }
    }
    val serverDeals = secondsLeft(controller.dealDeadline)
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
    ResultStage(height, fullWash = true) {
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
            MatchScorePill(model.matchUs, model.matchThem, model.matchTarget, winBonus = winBonus)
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
            controller.isActingHost -> {
                val left = minOf(secondsLeft, serverDeals ?: secondsLeft)
                val label = if (!abandonShowing && left > 0) "Next hand ($left)" else "Next hand"
                PaperButton(
                    label,
                    { dealing = true; controller.nextHand() },
                    // The count would be read out again every second.
                    Modifier.testTag("next-hand").readFirst(),
                    fill = Red,
                    color = PaperLight,
                    size = 20,
                    spoken = "Next hand",
                )
            }
            else -> WaitingNote(
                "waiting for the host to deal…" + (serverDeals?.takeIf { it <= TURN_CLOCK_SECONDS }?.let { " $it" } ?: "")
            )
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
    val thump = rememberThump()
    val tight = height < SHORT_LANDSCAPE
    val medallion = if (tight) 186.dp else MEDALLION
    val bustBadge = when {
        model.matchTarget > 0 && model.matchThem <= -model.matchTarget -> "THEY BUSTED"
        model.matchTarget > 0 && model.matchUs <= -model.matchTarget -> "BUSTED"
        else -> null
    }
    val earnedPts = controller.lastMatchEarnedPts
    val standingsCard = controller.matchStandings?.let { matchStandingsCard(it, earnedPts) }
    val scoreText = "${fmtScore(model.matchUs)} – ${fmtScore(model.matchThem)}"

    var claimedName by remember { mutableStateOf<String?>(null) }

    @Composable
    fun DetailsColumn(horizontalAlignment: Alignment.Horizontal) {
        Column(
            horizontalAlignment = horizontalAlignment,
            verticalArrangement = Arrangement.spacedBy(if (tight) 6.dp else 10.dp),
        ) {
            Txt(
                if (won) "You Win" else "Match Lost",
                Modifier.readFirst(),
                size = if (tight) 34 else 48,
                weight = FontWeight.W600,
                color = Color(0xFF221C19),
            )

            // Reserve exact fixed height from Frame 0 so arriving Standings never shifts the medallion or buttons.
            Box(
                Modifier.defaultMinSize(minHeight = if (tight) 52.dp else 64.dp),
                contentAlignment = Alignment.Center,
            ) {
                if (standingsCard != null) {
                    KintsugiRankRow(card = standingsCard, tight = tight, won = won)
                } else if (earnedPts > 0) {
                    SansTxt(
                        "+$earnedPts pts",
                        size = 15,
                        weight = FontWeight.W700,
                        color = Color(0xFF9C7227),
                        opacity = 0.75f,
                    )
                }
            }

            val showClaim = controller.isUnnamed && claimedName == null && (standingsCard == null || !standingsCard.named)
            if (showClaim) {
                Box(Modifier.widthIn(max = 264.dp).fillMaxWidth()) {
                    InlineNameClaimRow("Your name for Standings") { claimed ->
                        claimedName = claimed
                        controller.claimPlayerName(claimed, refreshStandings = false)
                    }
                }
            } else if (claimedName != null && standingsCard?.named != true) {
                SansTxt("Saved as $claimedName…", size = 12, weight = FontWeight.W500, color = Green)
            }

            Spacer(Modifier.size(if (tight) 2.dp else 8.dp))
            if (tight) {
                Row(
                    horizontalArrangement = Arrangement.spacedBy(12.dp),
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    PaperButton(
                        "Play again",
                        { controller.playAgain() },
                        Modifier.testTag("match-play-again"),
                        fill = Red,
                        color = PaperLight,
                        size = 19,
                        horizontal = 22.dp,
                    )
                    Box(
                        Modifier
                            .testTag("match-home")
                            .clickable(role = Role.Button) { controller.goHome() }
                            .padding(horizontal = 12.dp, vertical = 8.dp),
                    ) {
                        Txt("Home", size = 19, weight = FontWeight.W600, color = InkSoft, maxLines = 1)
                    }
                }
            } else {
                Column(
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(4.dp),
                ) {
                    PaperButton(
                        "Play again",
                        { controller.playAgain() },
                        Modifier.testTag("match-play-again").defaultMinSize(minWidth = 184.dp),
                        fill = Red,
                        color = PaperLight,
                        size = 22,
                        horizontal = 28.dp,
                    )
                    Box(
                        Modifier
                            .testTag("match-home")
                            .clickable(role = Role.Button) { controller.goHome() }
                            .padding(horizontal = 16.dp, vertical = 6.dp),
                    ) {
                        Txt("Home", size = 20, weight = FontWeight.W600, color = InkSoft)
                    }
                }
            }
        }
    }

    ResultStage(height, fullWash = true, tight = tight) { room ->
        if (tight && width > height && width >= RESULT_BESIDE) {
            Row(
                Modifier.testTag("match-over").padding(horizontal = 8.dp),
                verticalAlignment = Alignment.CenterVertically,
                horizontalArrangement = Arrangement.spacedBy(18.dp),
            ) {
                KintsugiHero(won, scoreText, bustBadge, medallion, onStamp = thump)
                DetailsColumn(Alignment.Start)
            }
        } else {
            Column(
                Modifier.testTag("match-over").widthIn(max = 350.dp).heightIn(max = room.coerceAtLeast(RESULT_LOWEST)),
                horizontalAlignment = Alignment.CenterHorizontally,
            ) {
                // The words and buttons take what they need, and the medallion fits in the rest.
                BoxWithConstraints(Modifier.weight(1f, fill = false)) {
                    KintsugiHero(won, scoreText, bustBadge, minOf(medallion, sizeNow().height), onStamp = thump)
                }
                DetailsColumn(Alignment.CenterHorizontally)
            }
        }
    }
}

private class KsSprayDrop(
    var x: Float,
    var y: Float,
    var vx: Float,
    var vy: Float,
    val r: Float,
    var rot: Float,
    val vrot: Float,
    val flake: Boolean,
    val color: Color,
    var life: Float,
    val decay: Float,
)

@Composable
private fun KintsugiHero(
    won: Boolean,
    scoreText: String,
    bustBadge: String?,
    heroSize: Dp,
    onStamp: () -> Unit,
) {
    val reduce = LocalReduceMotion.current
    val scale = heroSize / MEDALLION
    val medallionSize = 232.dp * scale
    val cardW = 80.dp * scale
    val cardH = 116.dp * scale
    val fanOffsetX = 38f * scale

    val discScale = remember(won) { Animatable(if (reduce) 1f else 1.38f) }
    val discAlpha = remember(won) { Animatable(if (reduce) 1f else 0f) }
    val ensoDeg = remember(won) { Animatable(if (reduce) 360f else 0f) }
    val scoreScale = remember(won) { Animatable(if (reduce) 1f else 0.76f) }
    val scoreAlpha = remember(won) { Animatable(if (reduce) 1f else 0f) }
    val leftDeal = remember(won) { Animatable(if (reduce) 1f else 0f) }
    val rightDeal = remember(won) { Animatable(if (reduce) 1f else 0f) }
    val leftFlip = remember(won) { Animatable(if (reduce) (if (won) 0f else 180f) else 180f) }
    val rightFlip = remember(won) { Animatable(if (reduce) (if (won) 0f else 180f) else 180f) }
    val flickAnim = remember { Animatable(0f) }
    var flickCount by remember { mutableStateOf(0) }

    LaunchedEffect(flickCount) {
        if (flickCount > 0 && !reduce) {
            flickAnim.animateTo(1f, tween(140, easing = FastOutSlowInEasing))
            flickAnim.animateTo(0f, tween(220, easing = FastOutSlowInEasing))
        }
    }

    // Live brush-tip ink & gold-leaf particle spray
    val drops = remember(won) { mutableListOf<KsSprayDrop>() }
    var fxTick by remember { mutableLongStateOf(0L) }
    val density = LocalDensity.current.density

    LaunchedEffect(won, reduce) {
        if (reduce) {
            onStamp()
            return@LaunchedEffect
        }
        launch {
            delay(160)
            launch { discAlpha.animateTo(1f, tween(160)) }
            discScale.animateTo(0.96f, tween(250, easing = FastOutSlowInEasing))
            onStamp()
            discScale.animateTo(1f, tween(140, easing = FastOutSlowInEasing))
        }
        launch {
            delay(230)
            val dur = 560L
            val t0 = android.os.SystemClock.uptimeMillis()
            var lastSpray = 0f
            val rnd = kotlin.random.Random(42)
            val medPx = medallionSize.value * density
            val heroPx = heroSize.value * density
            val cx = heroPx * 0.506f
            val cy = heroPx * 0.52f
            val brushR = medPx * 0.345f
            while (true) {
                val now = android.os.SystemClock.uptimeMillis()
                val t = ((now - t0).toFloat() / dur).coerceIn(0f, 1f)
                val eased = 1f - Math.pow((1.0 - t), 2.35).toFloat()
                val deg = eased * 360f
                ensoDeg.snapTo(deg)

                if (deg > 10f && deg < 342f && deg - lastSpray >= (if (won) 6.5f else 16f)) {
                    lastSpray = deg
                    val rad = Math.toRadians((98.0 + deg))
                    val tx = cx + kotlin.math.cos(rad).toFloat() * brushR
                    val ty = cy + kotlin.math.sin(rad).toFloat() * brushR
                    val tanX = -kotlin.math.sin(rad).toFloat()
                    val tanY = kotlin.math.cos(rad).toFloat()
                    val outX = kotlin.math.cos(rad).toFloat()
                    val outY = kotlin.math.sin(rad).toFloat()
                    val count = if (won) 2 else 1
                    repeat(count) {
                        val spd = (if (won) 1.5f + rnd.nextFloat() * 3.1f else 0.8f + rnd.nextFloat() * 1.2f) * density
                        val spread = (rnd.nextFloat() - 0.35f) * 1.35f
                        val isGold = won && rnd.nextFloat() < 0.48f
                        val isRed = won && !isGold && rnd.nextFloat() < 0.18f
                        drops.add(
                            KsSprayDrop(
                                x = tx + (rnd.nextFloat() - 0.5f) * 8f * density,
                                y = ty + (rnd.nextFloat() - 0.5f) * 8f * density,
                                vx = (tanX * 0.72f + outX * (0.55f + spread)) * spd,
                                vy = (tanY * 0.72f + outY * (0.55f + spread)) * spd,
                                r = (if (isGold) 1.8f + rnd.nextFloat() * 2.8f else 1.3f + rnd.nextFloat() * 2.6f) * density,
                                rot = rnd.nextFloat() * 360f,
                                vrot = (rnd.nextFloat() - 0.5f) * 10f,
                                flake = isGold,
                                color = when {
                                    isGold -> Color(0xFFD9AC52)
                                    isRed -> Red
                                    else -> Color(0xFF1C1714)
                                },
                                life = 1f,
                                decay = 0.016f + rnd.nextFloat() * 0.015f,
                            ),
                        )
                    }
                }
                if (t >= 1f) break
                delay(16)
            }
            ensoDeg.snapTo(360f)
        }
        launch {
            delay(230)
            repeat(95) {
                if (drops.isNotEmpty()) {
                    val iter = drops.iterator()
                    while (iter.hasNext()) {
                        val p = iter.next()
                        p.x += p.vx
                        p.y += p.vy
                        p.vx *= 0.94f
                        p.vy = p.vy * 0.94f + 0.04f * density
                        p.rot += p.vrot
                        p.life -= p.decay
                        if (p.life <= 0f) iter.remove()
                    }
                    fxTick++
                }
                delay(16)
            }
        }
        launch {
            delay(320)
            launch { scoreAlpha.animateTo(1f, tween(200)) }
            scoreScale.animateTo(1f, tween(320, easing = FastOutSlowInEasing))
        }
        launch {
            delay(380)
            leftDeal.animateTo(1f, tween(580, easing = FastOutSlowInEasing))
        }
        launch {
            delay(460)
            rightDeal.animateTo(1f, tween(600, easing = FastOutSlowInEasing))
        }
        if (won) {
            launch {
                delay(400)
                leftFlip.animateTo(0f, tween(600, easing = FastOutSlowInEasing))
            }
            launch {
                delay(490)
                rightFlip.animateTo(0f, tween(620, easing = FastOutSlowInEasing))
            }
        }
    }

    val inf = rememberInfiniteTransition(label = "kintsugi-idle")
    val rayAngle by inf.animateFloat(
        initialValue = 0f,
        targetValue = 360f,
        animationSpec = infiniteRepeatable(tween(32_000, easing = LinearEasing), RepeatMode.Restart),
        label = "rays",
    )
    val floatPhase by inf.animateFloat(
        initialValue = 0f,
        targetValue = 1f,
        animationSpec = infiniteRepeatable(tween(2_400, easing = FastOutSlowInEasing), RepeatMode.Reverse),
        label = "float",
    )
    val ensoBreath by inf.animateFloat(
        initialValue = 0f,
        targetValue = 1f,
        animationSpec = infiniteRepeatable(tween(2_700, easing = FastOutSlowInEasing), RepeatMode.Reverse),
        label = "enso-breath",
    )

    val idleFactor = if (reduce) 0f else 1f
    val flick = flickAnim.value

    Box(
        Modifier
            .size(heroSize)
            .readAs("The match: $scoreText")
            // Only for fun, so a screen reader isn't offered it.
            .pointerInput(Unit) { detectTapGestures { flickCount++ } },
        contentAlignment = Alignment.Center,
    ) {
        // Soft rotating warm parchment rays on victory
        if (won) {
            Canvas(Modifier.size(heroSize * 1.45f).alpha(discAlpha.value * 0.55f)) {
                val c = Offset(size.width / 2f, size.height / 2f)
                val r = size.minDimension / 2f
                for (i in 0 until 15) {
                    val start = rayAngle * idleFactor + i * 24f
                    drawArc(
                        brush = Brush.radialGradient(
                            colors = listOf(Color(0x30D5A956), Color.Transparent),
                            center = c,
                            radius = r,
                        ),
                        startAngle = start,
                        sweepAngle = 10f,
                        useCenter = true,
                        topLeft = Offset(c.x - r, c.y - r),
                        size = Size(r * 2f, r * 2f),
                    )
                }
            }
        }

        // 3D Flipping & Floating Cards behind the medallion
        Box(
            Modifier
                .align(Alignment.TopCenter)
                .size(width = heroSize * 0.85f, height = cardH + 22.dp),
            contentAlignment = Alignment.TopCenter,
        ) {
            listOf(true, false).forEach { isLeft ->
                val deal = if (isLeft) leftDeal.value else rightDeal.value
                val flip = if (isLeft) leftFlip.value else rightFlip.value
                val sign = if (isLeft) -1f else 1f
                val bob = (if (isLeft) floatPhase else 1f - floatPhase) * idleFactor * deal
                val rotY = flip + sign * (bob - 0.5f) * 11f
                val showBack = kotlin.math.abs(rotY) > 90f
                val faceRes = if (isLeft) R.drawable.kintsugi_card_jh else R.drawable.kintsugi_card_9s

                Image(
                    painter = painterResource(if (showBack) R.drawable.kintsugi_card_back else faceRes),
                    contentDescription = null,
                    contentScale = ContentScale.Crop,
                    modifier = Modifier
                        .padding(top = 4.dp)
                        .size(cardW, cardH)
                        .graphicsLayer {
                            alpha = deal.coerceIn(0f, 1f)
                            val tx = sign * (fanOffsetX * deal + 10f * flick + 3.5f * bob) * density
                            val ty = ((1f - deal) * 52f - 6f * bob - 9f * flick) * density
                            translationX = tx
                            translationY = ty
                            val sc = 0.68f + 0.32f * deal + 0.05f * flick
                            scaleX = sc * (if (showBack) -1f else 1f)
                            scaleY = sc
                            rotationZ = sign * (15.5f * deal + 5.5f * flick + 2.2f * bob)
                            rotationY = rotY
                            rotationX = (1f - deal) * 12f + bob * 3.5f
                            cameraDistance = 12f * density
                            shadowElevation = 10f * density * deal
                            shape = RoundedCornerShape(7.dp)
                            clip = true
                        },
                )
            }
        }

        // Medallion Disc + Live-Swept Black Sumi-e Enso Marker + Score
        Box(
            Modifier
                .padding(top = 20.dp * scale)
                .size(medallionSize),
            contentAlignment = Alignment.Center,
        ) {
            // Inner Lacquer Disc
            Image(
                painter = painterResource(if (won) R.drawable.kintsugi_disc_win else R.drawable.kintsugi_disc_loss),
                contentDescription = null,
                contentScale = ContentScale.Fit,
                modifier = Modifier
                    .fillMaxSize()
                    .graphicsLayer {
                        alpha = discAlpha.value
                        scaleX = discScale.value
                        scaleY = discScale.value
                    },
            )

            // Outer Black Sumi-e Enso Marker (live 360° clockwise brush sweep + living breathe)
            val sweep = ensoDeg.value
            val settled = sweep >= 359.5f
            Image(
                painter = painterResource(if (won) R.drawable.kintsugi_enso_win else R.drawable.kintsugi_enso_loss),
                contentDescription = null,
                contentScale = ContentScale.Fit,
                modifier = Modifier
                    .fillMaxSize()
                    .graphicsLayer {
                        compositingStrategy = CompositingStrategy.Offscreen
                        rotationZ = if (!settled) {
                            -7f * (1f - sweep / 360f)
                        } else {
                            (ensoBreath - 0.5f) * 3.2f * idleFactor
                        }
                        val bScale = if (settled) 1f + ensoBreath * 0.014f * idleFactor else 1f
                        scaleX = bScale
                        scaleY = bScale
                    }
                    .drawWithContent {
                        if (sweep > 0.5f) {
                            drawContent()
                            if (sweep < 359.5f) {
                                val clearSweep = 360f - sweep
                                drawArc(
                                    color = Color.Transparent,
                                    startAngle = 98f + sweep,
                                    sweepAngle = clearSweep,
                                    useCenter = true,
                                    topLeft = Offset(-size.width * 0.25f, -size.height * 0.25f),
                                    size = Size(size.width * 1.5f, size.height * 1.5f),
                                    blendMode = BlendMode.Clear,
                                )
                            }
                        }
                    },
            )

            // Gold-Embossed Score + Optional Bust Stamp
            Column(
                horizontalAlignment = Alignment.CenterHorizontally,
                modifier = Modifier
                    .padding(bottom = 4.dp)
                    .graphicsLayer {
                        alpha = scoreAlpha.value
                        scaleX = scoreScale.value
                        scaleY = scoreScale.value
                    },
            ) {
                val scoreBrush = if (won) {
                    Brush.verticalGradient(listOf(Color(0xFFFFF6DA), Color(0xFFE7BF6C), Color(0xFFB8872F)))
                } else {
                    Brush.verticalGradient(listOf(Color(0xFFF7EFE2), Color(0xFFD5C7B2)))
                }
                BasicText(
                    text = scoreText,
                    style = TextStyle(
                        fontFamily = Cormorant,
                        fontSize = (40 * scale).sp,
                        fontWeight = FontWeight.W600,
                        letterSpacing = 0.5.sp,
                        brush = scoreBrush,
                        shadow = Shadow(
                            color = Color(0x73220E0A),
                            offset = Offset(0f, 3f),
                            blurRadius = 6f,
                        ),
                        textAlign = TextAlign.Center,
                    ),
                )
                if (bustBadge != null) {
                    Spacer(Modifier.size(2.dp))
                    Box(
                        Modifier
                            .background(Color(0x61180C09), RoundedCornerShape(999.dp))
                            .border(1.dp, Color(0x8CF2CF83), RoundedCornerShape(999.dp))
                            .padding(horizontal = 8.dp, vertical = 2.dp),
                    ) {
                        SansTxt(
                            bustBadge,
                            size = if (scale < 1f) 8 else 9,
                            weight = FontWeight.W700,
                            color = Color(0xFFF9DF9D),
                            spacing = 1.1f,
                            maxLines = 1,
                        )
                    }
                }
            }
        }

        // Brush-tip ink droplets & gold-leaf flakes overlay
        if (fxTick >= 0L && drops.isNotEmpty()) {
            Canvas(Modifier.fillMaxSize()) {
                for (p in drops) {
                    if (p.life <= 0f) continue
                    val c = p.color.copy(alpha = (p.life * 0.88f).coerceIn(0f, 1f))
                    if (p.flake) {
                        rotate(p.rot, pivot = Offset(p.x, p.y)) {
                            drawRect(
                                color = c,
                                topLeft = Offset(p.x - p.r, p.y - p.r * 0.55f),
                                size = Size(p.r * 2f, p.r * 1.1f),
                            )
                        }
                    } else {
                        drawCircle(color = c, radius = p.r, center = Offset(p.x, p.y))
                    }
                }
            }
        }
    }
}

@Composable
private fun KintsugiRankRow(
    card: MatchStandingsCardData,
    tight: Boolean,
    won: Boolean,
) {
    val reduce = LocalReduceMotion.current
    val isLeader = card.named && card.rank == 1
    val startPts = (card.weeklyPoints - card.earnedPts).coerceAtLeast(0)

    val coinRotY = remember(card.rank, card.named) { Animatable(if (reduce) 0f else -88f) }
    val coinAlpha = remember(card.rank, card.named) { Animatable(if (reduce) 1f else 0f) }
    val animPts = remember(card.weeklyPoints, card.earnedPts) {
        Animatable(if (reduce || card.earnedPts <= 0) card.weeklyPoints.toFloat() else startPts.toFloat())
    }
    val brushProgress = remember(card.weeklyPoints) { Animatable(if (reduce) 1f else 0f) }

    LaunchedEffect(card.rank, card.named, card.weeklyPoints) {
        if (reduce) {
            coinRotY.snapTo(0f)
            coinAlpha.snapTo(1f)
            animPts.snapTo(card.weeklyPoints.toFloat())
            brushProgress.snapTo(1f)
            return@LaunchedEffect
        }
        launch {
            delay(80)
            launch { coinAlpha.animateTo(1f, tween(160)) }
            coinRotY.animateTo(0f, tween(500, easing = FastOutSlowInEasing))
        }
        launch {
            delay(160)
            brushProgress.animateTo(1f, tween(460, easing = FastOutSlowInEasing))
        }
        if (card.earnedPts > 0) {
            launch {
                delay(240)
                animPts.animateTo(card.weeklyPoints.toFloat(), tween(560, easing = FastOutSlowInEasing))
            }
        }
    }

    val density = LocalDensity.current.density
    val coinSize = if (tight) 46.dp else 54.dp
    val goldBorder = if (isLeader) Color(0xFFF0CA75) else Color(0xFFD5A956)

    Row(
        verticalAlignment = Alignment.CenterVertically,
        horizontalArrangement = Arrangement.spacedBy(13.dp),
    ) {
        // Dark-lacquer & gold 3D flipping Rank Coin
        Box(
            Modifier
                .size(coinSize)
                .graphicsLayer {
                    alpha = coinAlpha.value
                    rotationY = coinRotY.value
                    cameraDistance = 10f * density
                    shadowElevation = if (card.named) 6f * density else 0f
                    shape = CircleShape
                }
                .clip(CircleShape)
                .background(
                    when {
                        isLeader -> Brush.radialGradient(listOf(Color(0xFF6D4714), Color(0xFF2B1A07)))
                        card.named && card.rank > 0 -> Brush.radialGradient(listOf(Color(0xFF3D332C), Color(0xFF1A1411)))
                        else -> Brush.radialGradient(listOf(Ink.copy(alpha = 0.06f), Ink.copy(alpha = 0.06f)))
                    },
                )
                .drawBehind {
                    drawCircle(
                        color = if (card.named && card.rank > 0) goldBorder else Ink.copy(alpha = 0.35f),
                        style = Stroke(
                            width = 2.3.dp.toPx(),
                            pathEffect = if (!card.named) PathEffect.dashPathEffect(floatArrayOf(10f, 8f), 0f) else null,
                        ),
                    )
                },
            contentAlignment = Alignment.Center,
        ) {
            Txt(
                if (card.named && card.rank > 0) "#${card.rank}" else "—",
                size = if (tight) 22 else 26,
                weight = FontWeight.W600,
                color = if (card.named && card.rank > 0) Color(0xFFF3CF82) else InkSoft,
                maxLines = 1,
            )
        }

        // Points + Sumi Brush Underline + Goal
        Column(horizontalAlignment = Alignment.Start) {
            Row(
                verticalAlignment = Alignment.Bottom,
                horizontalArrangement = Arrangement.spacedBy(8.dp),
            ) {
                Txt(
                    "${animPts.value.toInt()} pts",
                    size = if (tight) 26 else 30,
                    weight = FontWeight.W600,
                    color = Color(0xFF221C19),
                    maxLines = 1,
                )
                if (card.earnedPts > 0) {
                    Txt(
                        "+${card.earnedPts}",
                        size = if (tight) 20 else 23,
                        weight = FontWeight.W600,
                        color = if (won) Color(0xFF9C7227) else Red,
                        maxLines = 1,
                    )
                }
            }

            // Hand-drawn sumi brush underline animating left-to-right
            Canvas(Modifier.width(if (tight) 124.dp else 144.dp).height(8.dp)) {
                val p = brushProgress.value.coerceIn(0f, 1f)
                if (p > 0.01f) {
                    val endX = size.width * p
                    val path = Path().apply {
                        moveTo(2f, size.height * 0.62f)
                        cubicTo(
                            size.width * 0.3f * p,
                            size.height * 0.34f,
                            size.width * 0.7f * p,
                            size.height * 0.44f,
                            endX,
                            size.height * 0.56f,
                        )
                    }
                    drawPath(
                        path = path,
                        color = Color(0xFF221C19).copy(alpha = 0.82f),
                        style = Stroke(width = 2.4.dp.toPx(), cap = StrokeCap.Round),
                    )
                }
            }

            SansTxt(
                card.goalLabel,
                size = 12,
                weight = FontWeight.W600,
                color = if (isLeader) Color(0xFF9C7227) else InkSoft,
                align = TextAlign.Start,
                maxLines = 1,
            )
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
        Txt("$name abandoned the match.", Modifier.readFirst(), size = 19, opacity = 0.85f)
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
                .unread()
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
                .unread()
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
        Modifier.absoluteOffset(x, y).size(NOTE_WIDTH, NOTE_HEIGHT).unread().testTag("bid-note-$seat"),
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
            .unread()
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
