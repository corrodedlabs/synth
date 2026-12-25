package dev.synth.app.ui

import androidx.compose.animation.AnimatedContent
import androidx.compose.animation.core.tween
import androidx.compose.animation.fadeIn
import androidx.compose.animation.fadeOut
import androidx.compose.animation.togetherWith
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.ScrollState
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.gestures.detectTapGestures
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.FlowRow
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.captionBar
import androidx.compose.foundation.layout.displayCutout
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.ime
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.union
import androidx.compose.foundation.layout.widthIn
import androidx.compose.foundation.layout.windowInsetsPadding
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.verticalScroll
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableFloatStateOf
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.rememberUpdatedState
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.runtime.setValue
import androidx.compose.runtime.withFrameNanos
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.PathEffect
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.input.pointer.pointerInput
import androidx.compose.ui.layout.Layout
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.selected
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.traversalIndex
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import dev.synth.app.openFullRules
import dev.synth.core.Suit

private val HelpInsets: WindowInsets
    @Composable get() = WindowInsets.displayCutout.union(WindowInsets.captionBar).union(WindowInsets.ime)

/** Smooth 0..1 progress between [start] and [end], clamped and ease-out cubic. */
private fun windowProgress(t: Float, start: Float, end: Float): Float {
    val raw = ((t - start) / (end - start)).coerceIn(0f, 1f)
    val inv = 1f - raw
    return 1f - inv * inv * inv
}

/**
 * Looping 0..1 progress driven by frame ticks that freezes cleanly in place while [paused] is true,
 * resuming from the exact same frame when released.
 */
@Composable
private fun rememberPausableLoop(durationMs: Int, paused: Boolean, staticValue: Float): Float {
    val reduce = LocalReduceMotion.current
    if (reduce) return staticValue
    val isPaused by rememberUpdatedState(paused)
    var progress by remember { mutableFloatStateOf(0f) }
    LaunchedEffect(durationMs) {
        var lastNs = 0L
        val durationNs = durationMs * 1_000_000.0
        while (true) {
            withFrameNanos { frameNs ->
                if (lastNs != 0L && !isPaused) {
                    val delta = (frameNs - lastNs).coerceIn(0L, 100_000_000L)
                    progress = ((progress + delta / durationNs) % 1.0).toFloat()
                }
                lastNs = frameNs
            }
        }
    }
    return progress
}

private fun Modifier.holdToPause(onPausedChange: (Boolean) -> Unit): Modifier =
    pointerInput(Unit) {
        detectTapGestures(
            onPress = {
                onPausedChange(true)
                try {
                    tryAwaitRelease()
                } finally {
                    onPausedChange(false)
                }
            },
        )
    }

@Composable
private fun PauseHint(paused: Boolean) {
    if (LocalReduceMotion.current) return
    Txt(
        if (paused) "Paused" else "Hold to pause",
        Modifier.unread(),
        size = 12,
        weight = if (paused) FontWeight.W600 else FontWeight.W400,
        color = if (paused) Red else Ink,
        opacity = if (paused) 0.9f else 0.45f,
        italic = !paused,
    )
}

/**
 * Compact 3-step visual quick guide (Cards → Bid → Play) with live looping card animations
 * using the table's real brushed-ink card art so new players grasp 28 at a glance.
 */
@Composable
internal fun HowToPlayOverlay(onClose: () -> Unit) {
    val context = LocalContext.current
    val dismissSource = remember { MutableInteractionSource() }
    var step by rememberSaveable { mutableStateOf(0) }
    ClosesOnBack(onClose)

    Box(Modifier.fillMaxSize(), contentAlignment = Alignment.Center) {
        // Scrim sits as a sibling behind the panel so taps inside the panel never dismiss it.
        Box(
            Modifier
                .fillMaxSize()
                .background(Ink.copy(alpha = 0.34f))
                .semantics { contentDescription = "Close"; traversalIndex = 1f }
                .clickable(dismissSource, indication = null, onClick = onClose),
        )
        BoxWithConstraints(
            Modifier
                .fillMaxSize()
                .windowInsetsPadding(HelpInsets),
            contentAlignment = Alignment.Center,
        ) {
            val (width, height) = sizeNow()
            // A phone on its side, or a split screen: less empty space, and on the first the words beside the picture.
            val short = height < 480.dp
            val beside = short && width >= 560.dp
            Panel(
                Modifier
                    .padding(vertical = if (short) 8.dp else 16.dp)
                    .widthIn(max = if (beside) 680.dp else 435.dp)
                    .fillMaxWidth(0.92f)
                    .testTag("help-panel"),
                fill = PaperLight,
                padding = if (short) 12.dp else 18.dp,
                entering = true,
            ) {
                val title = @Composable { Txt("How to play", Modifier.readFirst(), size = 24, weight = FontWeight.W500) }
                val tabs = @Composable { StepTabs(step) { step = it } }
                if (short) {
                    // On one line where both fit.
                    FlowRow(
                        horizontalArrangement = Arrangement.spacedBy(16.dp, Alignment.CenterHorizontally),
                        verticalArrangement = Arrangement.spacedBy(4.dp),
                        itemVerticalAlignment = Alignment.CenterVertically,
                    ) {
                        title()
                        tabs()
                    }
                } else {
                    title()
                    Spacer(Modifier.size(10.dp))
                    tabs()
                }
                Spacer(Modifier.size(if (short) 8.dp else 14.dp))
                // With large text in a small window the step scrolls, so the buttons below always show.
                Box(
                    Modifier
                        .weight(1f, fill = false)
                        .fillMaxWidth()
                        .verticalScroll(remember(step) { ScrollState(0) })
                        .heightIn(min = if (beside) 196.dp else if (short) 0.dp else 264.dp),
                    contentAlignment = Alignment.Center,
                ) {
                    AnimatedContent(
                        targetState = step,
                        transitionSpec = { fadeIn(tween(180)) togetherWith fadeOut(tween(140)) },
                        label = "help-step",
                    ) { current ->
                        when (current) {
                            0 -> HelpCardsStep(beside)
                            1 -> HelpBidStep(beside, short)
                            else -> HelpPlayStep(beside, short, onFullRules = { openFullRules(context) })
                        }
                    }
                }
                Spacer(Modifier.size(if (short) 8.dp else 12.dp))
                Box(Modifier.fillMaxWidth().height(1.dp).background(Ink.copy(alpha = 0.12f)))
                Spacer(Modifier.size(if (short) 6.dp else 10.dp))
                Row(
                    Modifier.fillMaxWidth(),
                    horizontalArrangement = Arrangement.SpaceBetween,
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    if (step > 0) {
                        LinkButton("Back", { step-- }, Modifier.testTag("help-back"), size = 16)
                    } else {
                        LinkButton("Close", onClose, Modifier.testTag("help-close"), size = 16)
                    }
                    // The steps at the top do the same, with names.
                    Row(Modifier.wordless(), horizontalArrangement = Arrangement.spacedBy(6.dp), verticalAlignment = Alignment.CenterVertically) {
                        repeat(3) { idx ->
                            Box(
                                Modifier
                                    .size(if (step == idx) 8.dp else 6.dp)
                                    .background(if (step == idx) Red else Ink.copy(alpha = 0.22f), CircleShape)
                                    .clickable { step = idx },
                            )
                        }
                    }
                    if (step < 2) {
                        PaperButton(
                            "Next",
                            { step++ },
                            Modifier.testTag("help-next"),
                            size = 16,
                            color = Red,
                            fill = Red.copy(alpha = 0.06f),
                            horizontal = 18.dp,
                        )
                    } else {
                        PaperButton(
                            "Got it",
                            onClose,
                            Modifier.testTag("help-close"),
                            size = 16,
                            color = Red,
                            fill = Red.copy(alpha = 0.08f),
                            horizontal = 18.dp,
                        )
                    }
                }
            }
        }
    }
}

/** The three steps by name, the one that shows raised. */
@Composable
private fun StepTabs(step: Int, onStep: (Int) -> Unit) {
    Row(
        Modifier
            .background(Ink.copy(alpha = 0.07f), RoundedCornerShape(999.dp))
            .border(1.dp, Ink.copy(alpha = 0.13f), RoundedCornerShape(999.dp))
            .padding(3.dp),
        horizontalArrangement = Arrangement.spacedBy(2.dp),
    ) {
        listOf("Cards", "Bid", "Play").forEachIndexed { idx, label ->
            val active = step == idx
            Box(
                Modifier
                    .testTag("help-step-$idx")
                    .semantics { selected = active }
                    .background(if (active) PaperLight else Color.Transparent, RoundedCornerShape(999.dp))
                    .then(
                        if (active) Modifier.border(1.dp, Ink.copy(alpha = 0.16f), RoundedCornerShape(999.dp))
                        else Modifier
                    )
                    .clickable(role = Role.Tab) { onStep(idx) }
                    .padding(horizontal = 14.dp, vertical = 5.dp),
                contentAlignment = Alignment.Center,
            ) {
                Txt(
                    "${idx + 1}. $label",
                    size = 14,
                    weight = if (active) FontWeight.W600 else FontWeight.W500,
                    color = if (active) Red else Ink,
                    opacity = if (active) 1f else 0.65f,
                )
            }
        }
    }
}

/** A step's picture, the first thing in [content], with its words under it, or [beside] it on a phone on its side. */
@Composable
private fun HelpStep(beside: Boolean, gap: Dp, modifier: Modifier = Modifier, content: @Composable () -> Unit) {
    Layout(content, modifier) { children, constraints ->
        val space = gap.roundToPx()
        val between = 16.dp.roundToPx()
        val pictureWidth = if (beside) (constraints.maxWidth - between) * 56 / 100 else constraints.maxWidth
        val wordsWidth = if (beside) constraints.maxWidth - between - pictureWidth else constraints.maxWidth
        val picture = children.first().measure(Constraints.fixedWidth(pictureWidth))
        val words = children.drop(1).map { it.measure(Constraints(maxWidth = wordsWidth)) }
        val wordsHeight = words.sumOf { it.height } + space * (words.size - 1)
        val height = if (beside) maxOf(picture.height, wordsHeight) else picture.height + space + wordsHeight
        layout(constraints.maxWidth, height) {
            picture.place(0, if (beside) (height - picture.height) / 2 else 0)
            val left = if (beside) pictureWidth + between else 0
            var y = if (beside) (height - wordsHeight) / 2 else picture.height + space
            words.forEach {
                it.place(left + (wordsWidth - it.width) / 2, y)
                y += it.height + space
            }
        }
    }
}

/** Step 1: Spotlight wave across J/9/A/10 point cards + visual 4-seat partner diagram. */
@Composable
private fun HelpCardsStep(beside: Boolean) {
    val atlas = rememberCardAtlas()
    var paused by remember { mutableStateOf(false) }
    val phase = rememberPausableLoop(durationMs = 5200, paused = paused, staticValue = 0.025f) * 4f
    val pointCards = listOf(
        Triple(3, 0, "3 pts"),
        Triple(1, 1, "2 pts"),
        Triple(0, 2, "1 pt"),
        Triple(2, 3, "1 pt"),
    )

    HelpStep(beside, gap = 10.dp, Modifier.holdToPause { paused = it }) {
        Row(
            Modifier.fillMaxWidth().readAs("A jack is worth 3 points, a nine 2, an ace 1 and a ten 1.").padding(top = 6.dp),
            horizontalArrangement = Arrangement.spacedBy(10.dp, Alignment.CenterHorizontally),
            verticalAlignment = Alignment.Bottom,
        ) {
            pointCards.forEachIndexed { idx, (suit, rank, pts) ->
                val dist = kotlin.math.abs(((phase - idx + 2f) % 4f + 4f) % 4f - 2f)
                val highlight = (1f - dist / 0.85f).coerceIn(0f, 1f)
                Column(
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(6.dp),
                    modifier = Modifier.graphicsLayer {
                        translationY = -7.dp.toPx() * highlight
                        val s = 1f + 0.06f * highlight
                        scaleX = s
                        scaleY = s
                    },
                ) {
                    if (atlas != null) {
                        AtlasCard(atlas, suit, rank, Modifier.size(width = 56.dp, height = 82.dp))
                    } else {
                        Box(
                            Modifier
                                .size(width = 56.dp, height = 82.dp)
                                .background(PaperDark, RoundedCornerShape(5.dp))
                                .border(1.dp, Ink.copy(alpha = 0.2f), RoundedCornerShape(5.dp)),
                        )
                    }
                    Box(
                        Modifier
                            .background(
                                Red.copy(alpha = 0.10f + 0.12f * highlight),
                                RoundedCornerShape(999.dp),
                            )
                            .padding(horizontal = 8.dp, vertical = 2.dp),
                    ) {
                        Txt(pts, size = 13, weight = FontWeight.W600, color = Red)
                    }
                }
            }
        }
        // Visual 4-seat partner diagram: Partner opposite You.
        Box(
            Modifier
                .fillMaxWidth()
                .readAs("Your partner sits opposite you. The players on your left and right are the other team.")
                .height(82.dp)
                .background(PaperDark.copy(alpha = 0.45f), RoundedCornerShape(8.dp))
                .border(1.dp, Ink.copy(alpha = 0.12f), RoundedCornerShape(8.dp)),
            contentAlignment = Alignment.Center,
        ) {
            Canvas(Modifier.fillMaxSize()) {
                val cx = size.width / 2f
                val cy = size.height / 2f
                drawLine(
                    color = Red.copy(alpha = 0.45f),
                    start = Offset(cx, 24.dp.toPx()),
                    end = Offset(cx, size.height - 24.dp.toPx()),
                    strokeWidth = 1.5.dp.toPx(),
                    pathEffect = PathEffect.dashPathEffect(floatArrayOf(6f, 6f)),
                )
                drawLine(
                    color = Ink.copy(alpha = 0.22f),
                    start = Offset(64.dp.toPx(), cy),
                    end = Offset(size.width - 64.dp.toPx(), cy),
                    strokeWidth = 1.2.dp.toPx(),
                    pathEffect = PathEffect.dashPathEffect(floatArrayOf(6f, 6f)),
                )
            }
            // Top: Partner
            SeatChip("Partner", Red, Modifier.align(Alignment.TopCenter).padding(top = 6.dp))
            // Bottom: You
            SeatChip("You", Red, Modifier.align(Alignment.BottomCenter).padding(bottom = 6.dp))
            // Left & Right: Opponents
            SeatChip("Them", Ink, Modifier.align(Alignment.CenterStart).padding(start = 18.dp))
            SeatChip("Them", Ink, Modifier.align(Alignment.CenterEnd).padding(end = 18.dp))
        }
        Txt("28 points in the deck · K, Q, 8, 7 = 0", size = 15, opacity = 0.72f)
        PauseHint(paused)
    }
}

@Composable
private fun SeatChip(label: String, color: Color, modifier: Modifier = Modifier) {
    Box(
        modifier
            .background(PaperLight, RoundedCornerShape(999.dp))
            .border(1.dp, color.copy(alpha = 0.48f), RoundedCornerShape(999.dp))
            .padding(horizontal = 9.dp, vertical = 2.dp),
    ) {
        Txt(label, size = 12, weight = FontWeight.W600, color = color, maxLines = 1)
    }
}

/** Step 2: Live looping mini-animation — Deal 4 cards → Bid 16..18 → Flip hidden trump face-down. */
@Composable
private fun HelpBidStep(beside: Boolean, short: Boolean) {
    val atlas = rememberCardAtlas()
    var paused by remember { mutableStateOf(false) }
    val t = rememberPausableLoop(durationMs = 8400, paused = paused, staticValue = 0.85f)

    val dealP = windowProgress(t, 0.03f, 0.22f)
    val bidVisible = t >= 0.26f
    val bidValue = when {
        t < 0.36f -> "16"
        t < 0.45f -> "17"
        else -> "18"
    }
    val bidPop = windowProgress(t, 0.26f, 0.34f)
    val trumpAppear = windowProgress(t, 0.56f, 0.65f)
    // 0 = face up (♥︎), 1 = face down (card back), then holds cleanly until loop restart.
    val trumpFlip = windowProgress(t, 0.68f, 0.82f)
    val stageCaption = when {
        t < 0.26f -> "1. Everyone gets 4 cards"
        t < 0.56f -> "2. Bid points (16–28)"
        else -> "3. Winner hides the trump suit"
    }

    val sampleHand = listOf(3 to 0, 0 to 1, 0 to 2, 2 to 7)

    HelpStep(beside, gap = 10.dp) {
        // Animated mini-table stage (Column layout guarantees zero overlap at every phone size)
        Column(
            Modifier
                .fillMaxWidth()
                .readAs("Everyone gets 4 cards, then bids points, from 16 to 28. The winner hides the trump suit.")
                .height(if (short) 190.dp else 212.dp)
                .background(PaperDark.copy(alpha = 0.50f), RoundedCornerShape(10.dp))
                .border(1.dp, Ink.copy(alpha = 0.13f), RoundedCornerShape(10.dp))
                .holdToPause { paused = it }
                .padding(horizontal = 10.dp, vertical = 10.dp),
            horizontalAlignment = Alignment.CenterHorizontally,
            verticalArrangement = Arrangement.SpaceBetween,
        ) {
            // Top stage pill
            Box(
                Modifier
                    .background(PaperLight, RoundedCornerShape(999.dp))
                    .border(1.dp, Ink.copy(alpha = 0.15f), RoundedCornerShape(999.dp))
                    .padding(horizontal = 12.dp, vertical = 3.dp),
            ) {
                Txt(stageCaption, size = 13, weight = FontWeight.W600, color = if (t >= 0.56f) Red else Ink)
            }

            // Middle row: Bid seal on left, 3D flipping secret trump card on right
            Row(
                Modifier.fillMaxWidth().height(84.dp),
                horizontalArrangement = Arrangement.SpaceEvenly,
                verticalAlignment = Alignment.CenterVertically,
            ) {
                Column(
                    Modifier.graphicsLayer {
                        val a = if (bidVisible) bidPop else 0f
                        alpha = a
                        val s = 0.72f + 0.28f * a
                        scaleX = s
                        scaleY = s
                    },
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(3.dp),
                ) {
                    Box(
                        Modifier
                            .size(48.dp)
                            .background(Red, CircleShape)
                            .border(2.dp, PaperLight, CircleShape),
                        contentAlignment = Alignment.Center,
                    ) {
                        Txt(bidValue, size = 21, weight = FontWeight.W600, color = PaperLight)
                    }
                    Txt(
                        if (t >= 0.46f) "You win bid" else "Bidding…",
                        size = 12,
                        weight = FontWeight.W600,
                        color = Red,
                    )
                }

                Column(
                    Modifier.graphicsLayer {
                        alpha = trumpAppear
                        val s = 0.75f + 0.25f * trumpAppear
                        scaleX = s
                        scaleY = s
                    },
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(3.dp),
                ) {
                    SuitCard(
                        suit = Suit.HEARTS,
                        turn = trumpFlip,
                        modifier = Modifier.size(width = 44.dp, height = 62.dp),
                        glyphSize = 22,
                    )
                    Txt(
                        if (trumpFlip > 0.5f) "Hidden!" else "Pick ♥︎",
                        size = 12,
                        weight = FontWeight.W600,
                        color = Red,
                    )
                }
            }

            // Bottom: 4 real brushed-ink cards fanning in
            Box(
                Modifier.height(58.dp),
                contentAlignment = Alignment.Center,
            ) {
                sampleHand.forEachIndexed { idx, (suit, rank) ->
                    val spread = (idx - 1.5f) * dealP
                    if (atlas != null) {
                        AtlasCard(
                            atlas,
                            suit,
                            rank,
                            Modifier
                                .size(width = 38.dp, height = 54.dp)
                                .graphicsLayer {
                                    alpha = dealP
                                    translationX = spread * 22.dp.toPx()
                                    translationY = kotlin.math.abs(spread) * 2.5.dp.toPx() + (1f - dealP) * 14.dp.toPx()
                                    rotationZ = spread * 6f
                                },
                        )
                    }
                }
            }
        }
        Txt(
            "After hiding trump, 4 more cards are dealt (8 each).",
            size = 15,
            opacity = 0.72f,
        )
        PauseHint(paused)
    }
}

/** Step 3: Live looping trick animation — J♠ led → No ♠? → Reveal ♥︎ trump → 9♥ beats J♠! */
@Composable
private fun HelpPlayStep(beside: Boolean, short: Boolean, onFullRules: () -> Unit) {
    val atlas = rememberCardAtlas()
    var paused by remember { mutableStateOf(false) }
    val t = rememberPausableLoop(durationMs = 9500, paused = paused, staticValue = 0.86f)

    val oppPlay = windowProgress(t, 0.04f, 0.18f)
    val askPulse = t in 0.24f..0.44f
    // Hidden trump starts face-down (1f) and flips face-up (0f) when revealed, then holds the win cleanly.
    val revealTurn = 1f - windowProgress(t, 0.34f, 0.48f)
    val trumpRevealed = revealTurn < 0.5f
    val myPlay = windowProgress(t, 0.54f, 0.68f)
    val winPop = windowProgress(t, 0.70f, 0.78f)

    val stageCaption = when {
        t < 0.24f -> "1. Opponent plays J♠︎"
        t < 0.52f -> "2. No ♠︎? Tap Reveal trump"
        else -> "3. Any ♥︎ trump beats J♠︎!"
    }

    HelpStep(beside, gap = if (short) 5.dp else 8.dp) {
        Column(
            Modifier
                .fillMaxWidth()
                .readAs("An opponent leads the jack of spades and you have no spade: tap Reveal trump. Any trump beats the jack.")
                .height(if (short && !beside) 160.dp else 196.dp)
                .background(PaperDark.copy(alpha = 0.50f), RoundedCornerShape(10.dp))
                .border(1.dp, Ink.copy(alpha = 0.13f), RoundedCornerShape(10.dp))
                .holdToPause { paused = it }
                .padding(horizontal = 10.dp, vertical = 10.dp),
            horizontalAlignment = Alignment.CenterHorizontally,
            verticalArrangement = Arrangement.SpaceBetween,
        ) {
            // Top stage pill
            Box(
                Modifier
                    .background(PaperLight, RoundedCornerShape(999.dp))
                    .border(
                        1.dp,
                        (if (winPop > 0.5f) Green else if (trumpRevealed) Red else Ink).copy(alpha = 0.25f),
                        RoundedCornerShape(999.dp),
                    )
                    .padding(horizontal = 12.dp, vertical = 3.dp),
            ) {
                Txt(
                    stageCaption,
                    size = 13,
                    weight = FontWeight.W600,
                    color = when {
                        winPop > 0.5f -> Green
                        trumpRevealed -> Red
                        else -> Ink
                    },
                )
            }

            // Three clean columns: Opponent's J♠ | Your 9♥ trumping | Flipping Trump card
            Row(
                Modifier.fillMaxWidth().weight(1f),
                horizontalArrangement = Arrangement.SpaceEvenly,
                verticalAlignment = Alignment.CenterVertically,
            ) {
                // Left: Opponent's J♠ (highest spade) gliding in, then dimmed once trumped
                Column(
                    Modifier.graphicsLayer {
                        alpha = oppPlay * (1f - 0.50f * winPop)
                        translationX = -(1f - oppPlay) * 24.dp.toPx()
                        rotationZ = -4f
                    },
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(4.dp),
                ) {
                    if (atlas != null) {
                        AtlasCard(atlas, 3, 0, Modifier.size(width = 50.dp, height = 72.dp))
                    }
                    Txt("♠︎ led", size = 12, opacity = 0.72f)
                }

                // Center: Your 9♥ gliding up to trump J♠
                Column(
                    Modifier.graphicsLayer {
                        alpha = myPlay
                        translationY = (1f - myPlay) * 34.dp.toPx()
                        rotationZ = 3f
                        val s = 1f + 0.06f * winPop
                        scaleX = s
                        scaleY = s
                    },
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(4.dp),
                ) {
                    if (atlas != null) {
                        AtlasCard(atlas, 0, 1, Modifier.size(width = 52.dp, height = 76.dp))
                    }
                    Box(
                        Modifier
                            .alpha(winPop)
                            .background(Green, RoundedCornerShape(999.dp))
                            .padding(horizontal = 9.dp, vertical = 2.dp),
                    ) {
                        Txt("9♥︎ wins!", size = 12, weight = FontWeight.W600, color = PaperLight)
                    }
                }

                // Right: Hidden trump card flipping open to ♥︎!
                Column(
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(4.dp),
                ) {
                    SuitCard(
                        suit = Suit.HEARTS,
                        turn = revealTurn,
                        modifier = Modifier.size(width = 44.dp, height = 64.dp),
                        glyphSize = 22,
                    )
                    Box(
                        Modifier
                            .background(
                                if (askPulse) Red else if (trumpRevealed) Red.copy(alpha = 0.12f) else PaperLight,
                                RoundedCornerShape(999.dp),
                            )
                            .border(1.dp, Red.copy(alpha = 0.35f), RoundedCornerShape(999.dp))
                            .padding(horizontal = 7.dp, vertical = 2.dp),
                    ) {
                        Txt(
                            when {
                                trumpRevealed -> "♥︎ Trump"
                                askPulse -> "Reveal!"
                                else -> "Hidden"
                            },
                            size = 11,
                            weight = FontWeight.W600,
                            color = if (askPulse) PaperLight else Red,
                        )
                    }
                }
            }
        }
        PauseHint(paused)
        Txt(
            "Hit your bid: +1 (+2 on 20+) · Quick to 2, Classic to 6",
            size = 14,
            opacity = 0.72f,
        )
        LinkButton(
            "Full rules, with examples",
            onFullRules,
            Modifier.testTag("help-full-rules"),
            size = 15,
        )
    }
}
