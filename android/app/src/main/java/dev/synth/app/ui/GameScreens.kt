package dev.synth.app.ui

import dev.synth.core.seatsNote
import android.content.ActivityNotFoundException
import android.content.Context
import android.content.Intent
import android.net.Uri
import android.os.SystemClock
import androidx.compose.animation.AnimatedContent
import androidx.compose.animation.fadeIn
import androidx.compose.animation.fadeOut
import androidx.compose.animation.togetherWith
import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.RepeatMode
import androidx.compose.animation.core.animateFloat
import androidx.compose.animation.core.infiniteRepeatable
import androidx.compose.animation.core.rememberInfiniteTransition
import androidx.compose.animation.core.tween
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.interaction.collectIsFocusedAsState
import androidx.compose.foundation.interaction.collectIsPressedAsState
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.absoluteOffset
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.layout.requiredSize
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.captionBar
import androidx.compose.foundation.layout.displayCutout
import androidx.compose.foundation.layout.ime
import androidx.compose.foundation.layout.union
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.systemBars
import androidx.compose.foundation.layout.widthIn
import androidx.compose.foundation.layout.windowInsetsPadding
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.BasicText
import androidx.compose.foundation.text.BasicTextField
import androidx.compose.foundation.text.KeyboardActions
import androidx.compose.foundation.text.KeyboardOptions
import androidx.compose.foundation.text.selection.LocalTextSelectionColors
import androidx.compose.foundation.text.selection.TextSelectionColors
import androidx.compose.foundation.verticalScroll
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.runtime.setValue
import androidx.compose.ui.Alignment
import androidx.compose.ui.ExperimentalComposeUiApi
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.PathEffect
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.graphics.drawscope.translate
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.SolidColor
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.focus.focusRequester
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalFocusManager
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.selected
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.testTagsAsResourceId
import androidx.compose.ui.text.SpanStyle
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.input.ImeAction
import androidx.compose.ui.text.input.KeyboardCapitalization
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.withStyle
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.BuildConfig
import dev.synth.app.GameController
import dev.synth.app.UpdateOffer
import dev.synth.app.openFullRules
import dev.synth.core.GamePhase
import dev.synth.core.PlayerProfile
import dev.synth.core.StandingsData
import dev.synth.core.StandingsRow
import dev.synth.core.StandingsWindow
import dev.synth.core.StandingsYou
import dev.synth.core.memberDisplayName
import dev.synth.core.searchSeats
import dev.synth.core.secondsShown
import dev.synth.core.playerProfile
import kotlinx.coroutines.delay

private const val NAME_LIMIT = 20
private val HOME_TABLE_WIDTH = 300.dp
private val HOME_TABLE_HEIGHT = 190.dp
private val START_REST_HEIGHT = 432.dp // the start screen below its table, with the small title, at its taller (friends) step
private val HOME_STEP_SAVING = 56.dp  // the first step, two buttons and a link, is this much shorter
private val SIDEWAYS_HEIGHT = 620.dp   // a window wider than this tall and shorter than this is a phone on its side
private val SIDEWAYS_WIDTH = 480.dp    // narrower than this, it's a portrait phone with its keyboard up
private val BRAND_HEIGHT = 420.dp      // below this, a portrait phone has its keyboard up: no room for the title and table
private const val MAX_FONT_SCALE = 1.3f
private val LOBBY_TIGHT = 400.dp       // a phone on its side shorter than this has to squeeze the lobby to fit
private val SEARCH_REST = 300.dp       // the search screen's title, clock and buttons, beside its ring of seats in portrait
private val LOBBY_REST = 216.dp        // the lobby's title, button and links, beside its ring of seats in portrait

/**
 * Everything above the table. Only the menus and real panels take touches: during play nothing here is
 * full screen, so a tap that lands on no panel reaches the SDL surface below.
 */
@OptIn(ExperimentalComposeUiApi::class)
@Composable
fun GameScreens(controller: GameController, shareInvite: (String) -> Unit) {
    var name by rememberSaveable { mutableStateOf(controller.playerName) }
    LaunchedEffect(controller.savedPlayerName) {
        if (controller.savedPlayerName.isNotBlank() && name != controller.savedPlayerName) {
            name = controller.savedPlayerName
        }
    }
    var fetchingStandings by remember { mutableStateOf(false) }
    var showingHelp by rememberSaveable { mutableStateOf(false) }
    val phase = controller.uiModel.phase
    val standings = controller.standings

    // The seats, notes and panels are laid out around a size of type, and past this they run into each other.
    val density = LocalDensity.current
    val capped = if (density.fontScale > MAX_FONT_SCALE) Density(density.density, MAX_FONT_SCALE) else density
    CompositionLocalProvider(LocalReduceMotion provides controller.reduceMotion, LocalDensity provides capped) {
    Box(Modifier.fillMaxSize().semantics { testTagsAsResourceId = true }) {
        when {
            controller.updateRequiredVersion != null -> UpdateRequiredScreen()
            controller.isReconnecting -> ReconnectingScreen(controller)
            standings != null || fetchingStandings -> StandingsScreen(
                data = standings,
                window = controller.standingsWindow,
                loading = controller.standingsLoading,
                onWindow = { next -> controller.showStandings(name, next) },
                onClaimName = { claimed ->
                    name = claimed.take(NAME_LIMIT)
                    controller.claimPlayerName(name, refreshStandings = true)
                },
                onClose = {
                    fetchingStandings = false
                    controller.closeStandings()
                },
            )
            phase == GamePhase.IDLE -> StartScreen(
                controller,
                name,
                onName = {
                    val clipped = it.take(NAME_LIMIT)
                    name = clipped
                    controller.updatePlayerName(clipped)
                },
                onStandings = {
                    fetchingStandings = true
                    controller.showStandings(name, StandingsWindow.WEEK)
                },
                onHelp = { showingHelp = true },
            )
            phase == GamePhase.CONNECTING -> ConnectingScreen(controller)
            // Play online seated us: no lobby, the deal is on its way.
            // The dealer's shuffle before the first deal shows on the table itself.
            phase == GamePhase.LOBBY && controller.shuffling -> PlayOverlay(controller, onHelp = { showingHelp = true })
            phase == GamePhase.SEARCHING || (phase == GamePhase.LOBBY && controller.uiModel.online) ->
                SearchScreen(controller, name, found = phase == GamePhase.LOBBY)
            phase == GamePhase.LOBBY -> LobbyScreen(controller, shareInvite)
            else -> PlayOverlay(controller, onHelp = { showingHelp = true })
        }
        if (showingHelp && controller.updateRequiredVersion == null && !controller.isReconnecting) {
            HowToPlayOverlay(onClose = { showingHelp = false })
        }
    }
    }
}

// The caption bar is the window handle Android draws at the top of a tablet's screen. Phones report none.
private val MenuInsets: WindowInsets
    @Composable get() = WindowInsets.displayCutout.union(WindowInsets.captionBar).union(WindowInsets.ime)

/** Opaque paper for the menus, scrolled when a short screen or the keyboard leaves too little room. */
@Composable
private fun PaperScreen(modifier: Modifier = Modifier, content: @Composable () -> Unit) {
    Box(
        modifier
            .fillMaxSize()
            .paperBackground()
            .takesTouches()
            .windowInsetsPadding(MenuInsets),
        contentAlignment = Alignment.Center,
    ) { content() }
}

@Composable
private fun StatusNote(text: String, modifier: Modifier = Modifier) {
    if (text.isNotEmpty()) {
        Txt(text, modifier.testTag("status").padding(horizontal = 16.dp), size = 17, opacity = 0.75f)
    }
}

// --- start ---

/**
 * The way in is a table with your seat waiting at it. Two big buttons say plainly who you'll play with: Play online,
 * where the server finds people and bots fill in, and Play with friends, whose step holds the match types as cards
 * to pick up before opening a table. An invite link joins its table from here. The table gives way when
 * a short phone or the keyboard leaves too little room. A phone on its side has it beside the buttons instead.
 */
private fun isValidPlayerName(name: String): Boolean = name.trim().isNotEmpty()

@Composable
private fun StartScreen(
    controller: GameController,
    name: String,
    onName: (String) -> Unit,
    onStandings: () -> Unit,
    onHelp: () -> Unit,
) {
    var target by rememberSaveable { mutableStateOf(2) }
    // The Play with friends step, where the match length is picked.
    var friends by rememberSaveable { mutableStateOf(false) }
    var nameError by remember { mutableStateOf(false) }
    val nameFocus = remember { FocusRequester() }
    val focus = LocalFocusManager.current
    val invite = controller.joinTarget

    fun requireName(): Boolean {
        if (isValidPlayerName(name)) {
            nameError = false
            return true
        }
        nameError = true
        runCatching { nameFocus.requestFocus() }
        return false
    }

    @Composable
    fun controls(compact: Boolean, inset: Dp) {
        NameField(
            name = name,
            onName = {
                if (isValidPlayerName(it)) nameError = false
                onName(it)
            },
            onDone = { focus.clearFocus() },
            error = nameError,
            focusRequester = nameFocus,
        )
        if (nameError) {
            Spacer(Modifier.size(3.dp))
            Txt("Please enter your name to play", Modifier.testTag("name-error"), size = 14, color = Red)
        }
        Spacer(Modifier.size(if (compact) 6.dp else 12.dp))

        if (invite != null) {
            val checking = controller.joinChecking
            PaperButton(
                if (checking) "Finding “$invite”…" else "Join “$invite”",
                { if (requireName()) { focus.clearFocus(); controller.joinByLink(name, invite) } },
                Modifier.testTag("invite-join").padding(horizontal = 12.dp).widthIn(min = 240.dp, max = 330.dp),
                enabled = !checking,
                size = 19,
                fill = PressTint,
                spacing = 1f,
            )
            controller.joinStatus?.takeIf { !checking }?.let {
                Txt(seatsNote(it.seated), Modifier.testTag("invite-seats"), size = 15, italic = true, opacity = 0.8f)
            }
            LinkButton("not this time", { controller.dismissJoin() }, Modifier.testTag("invite-dismiss"))
            Spacer(Modifier.size(if (compact) 4.dp else 10.dp))
        }
        // The link's table can't be joined: why, in the button's place, above the usual ways to play.
        controller.tableNote?.let { note ->
            Txt(
                note,
                Modifier.testTag("invite-unavailable").padding(horizontal = 24.dp).widthIn(max = 340.dp),
                size = if (compact) 16 else 18,
                italic = true,
            )
            Spacer(Modifier.size(if (compact) 6.dp else 12.dp))
        }

        val squeezed = compact && invite != null
        val buttonHeight = if (squeezed) 42.dp else if (compact) 50.dp else 62.dp
        val buttonFont = if (squeezed) 21 else if (compact) 25 else 28
        val buttonModifier = Modifier.padding(horizontal = inset).widthIn(max = 330.dp).fillMaxWidth().height(buttonHeight)
        if (friends) {
            // Play with friends: how long the match runs, then a table to invite them to.
            Txt("Play with friends", Modifier.testTag("friends-title"), size = if (compact) 21 else 24, weight = FontWeight.W500)
            Spacer(Modifier.size(if (compact) 6.dp else 10.dp))
            val cardHeight = if (squeezed) 50.dp else if (compact) 62.dp else 84.dp
            Row(horizontalArrangement = Arrangement.spacedBy(12.dp), verticalAlignment = Alignment.CenterVertically) {
                // A narrow column leaves no margin for the unpicked card's tilt.
                val cardWidth = if (inset < 44.dp) 124.dp else 132.dp
                TargetChoice("Quick", "first to 2", target == 2, -2f, cardWidth, cardHeight, Modifier.testTag("target-quick")) { target = 2 }
                TargetChoice("Classic", "first to 6", target == 6, 2f, cardWidth, cardHeight, Modifier.testTag("target-classic")) { target = 6 }
            }
            Spacer(Modifier.size(if (squeezed) 6.dp else if (compact) 10.dp else 16.dp))
            BigSealButton("Open a table", Modifier.testTag("create-button").then(buttonModifier), fontSize = buttonFont) {
                if (requireName()) {
                    focus.clearFocus()
                    controller.createTable(name, target)
                }
            }
            Spacer(Modifier.size(if (compact) 4.dp else 12.dp))
            LinkButton("back", { focus.clearFocus(); friends = false }, Modifier.testTag("friends-back"), size = 18)
        } else {
            // Online is the headline: the server finds people, and bots fill the seats it can't.
            BigSealButton("Play online", Modifier.testTag("play-online").then(buttonModifier), fontSize = buttonFont) {
                if (requireName()) {
                    focus.clearFocus()
                    controller.playOnline(name)
                }
            }
            // The torn edges and tilts reach past each button's box, so they need a clear gap to look apart.
            Spacer(Modifier.size(if (squeezed) 10.dp else if (compact) 14.dp else 22.dp))
            BigSealButton(
                "Play with friends",
                Modifier.testTag("friends-button").then(buttonModifier),
                fontSize = buttonFont,
                fill = Ink,
                edge = Color(0xFF241C18),
                tilt = 1.1f,
            ) {
                if (requireName()) {
                    focus.clearFocus()
                    friends = true
                }
            }
            Spacer(Modifier.size(if (compact) 4.dp else 12.dp))
            Row(
                horizontalArrangement = Arrangement.spacedBy(6.dp),
                verticalAlignment = Alignment.CenterVertically,
            ) {
                LinkButton("Standings", { focus.clearFocus(); onStandings() }, Modifier.testTag("standings-button"), size = 18)
                Txt("·", size = 16, opacity = 0.4f)
                LinkButton("How to play", { focus.clearFocus(); onHelp() }, Modifier.testTag("help-button"), size = 18)
            }
        }
        Spacer(Modifier.size(if (compact) 2.dp else 6.dp))
        // goHome leaves the last status behind: an abandoned connection attempt says nothing true here.
        StatusNote(controller.statusText.takeUnless { it == "Connecting…" || it == "Rejoining your match…" }.orEmpty())
        UpdateNote(controller, compact)
    }

    PaperScreen {
        BoxWithConstraints(Modifier.fillMaxSize()) {
            val height = maxHeight
            val inset = if (maxWidth < 340.dp) 20.dp else 44.dp
            // Two columns only on a phone that's really on its side. A keyboard also makes a portrait phone wider
            // than it is tall, and two columns there are too narrow for the buttons.
            if (maxWidth > height && height < SIDEWAYS_HEIGHT && maxWidth >= SIDEWAYS_WIDTH) {
                Row(Modifier.fillMaxSize(), verticalAlignment = Alignment.CenterVertically) {
                    // The keyboard leaves room only for the name.
                    if (height >= 210.dp) {
                        Column(Modifier.weight(1f), horizontalAlignment = Alignment.CenterHorizontally) {
                            Txt("28", size = 56, weight = FontWeight.W500, spacing = 6f)
                            HomeTable(name, ((height - 90.dp) / HOME_TABLE_HEIGHT).coerceIn(0.5f, 1f))
                        }
                    }
                    Column(
                        Modifier.weight(1f).fillMaxHeight().verticalScroll(rememberScrollState()).padding(vertical = 8.dp),
                        horizontalAlignment = Alignment.CenterHorizontally,
                        verticalArrangement = Arrangement.Center,
                    ) { controls(compact = true, inset = 16.dp) }
                }
            } else {
                val short = height < 600.dp
                val updateVisible = controller.updateOffer != UpdateOffer.NONE
                val rest = START_REST_HEIGHT - (if (friends) 0.dp else HOME_STEP_SAVING) +
                    (if (short) 0.dp else 24.dp) + (if (invite != null) 98.dp else 0.dp) +
                    (if (updateVisible) 116.dp else 0.dp)
                val scale = minOf(
                    ((height - rest) / HOME_TABLE_HEIGHT).coerceIn(0.5f, 1f),
                    (maxWidth - 8.dp) / HOME_TABLE_WIDTH,
                )
                Column(
                    Modifier.fillMaxWidth().verticalScroll(rememberScrollState()).padding(vertical = 14.dp),
                    horizontalAlignment = Alignment.CenterHorizontally,
                ) {
                    // With the keyboard up there's no room for the brand: the field being typed in comes first.
                    if (height >= BRAND_HEIGHT) {
                        Txt("28", size = if (short) 56 else 76, weight = FontWeight.W500, spacing = 6f)
                        // An invite takes its room on a smaller phone, and the table is only decoration.
                        if (height - rest >= HOME_TABLE_HEIGHT / 2) HomeTable(name, scale)
                        Spacer(Modifier.size(10.dp))
                    }
                    controls(compact = false, inset = inset)
                }
            }
        }
    }
}

/** Four seats around a small fan of real cards. Yours has your initial in it, and the others are waiting. */
@Composable
private fun HomeTable(name: String, scale: Float) {
    val atlas = rememberCardAtlas()
    Box(Modifier.size(width = HOME_TABLE_WIDTH * scale, height = HOME_TABLE_HEIGHT * scale), contentAlignment = Alignment.Center) {
        Box(
            Modifier.requiredSize(width = HOME_TABLE_WIDTH, height = HOME_TABLE_HEIGHT).graphicsLayer {
                scaleX = scale
                scaleY = scale
            },
        ) {
            fun place(x: Int, y: Int) = Modifier.absoluteOffset((x - 24).dp, (y - 24).dp).size(48.dp)
            Box(place(150, 22), contentAlignment = Alignment.Center) { BrushedEnso(false, Modifier.alpha(0.55f)) }
            Box(place(36, 92), contentAlignment = Alignment.Center) { BrushedEnso(false, Modifier.alpha(0.55f)) }
            Box(place(264, 92), contentAlignment = Alignment.Center) { BrushedEnso(false, Modifier.alpha(0.55f)) }
            Box(place(150, 164), contentAlignment = Alignment.Center) {
                BrushedEnso(false)
                Txt(name.trim().take(1).uppercase().ifEmpty { "?" }, size = 19, weight = FontWeight.W600, color = Red, spacing = 0f)
            }
            if (atlas != null) {
                // Jack of spades, ace of hearts, nine of diamonds, ten of clubs: the cards that carry the points.
                listOf(3 to 0, 0 to 2, 1 to 1, 2 to 3).forEachIndexed { i, (suit, rank) ->
                    val spread = i - 1.5f
                    AtlasCard(
                        atlas,
                        suit,
                        rank,
                        Modifier
                            .absoluteOffset((121 + spread * 27).dp, (48 + kotlin.math.abs(spread) * 4).dp)
                            .size(width = 58.dp, height = 86.dp)
                            .graphicsLayer { rotationZ = spread * 9f },
                    )
                }
            }
        }
    }
}

/** The loudest button in the game: a red seal that presses into the paper. */
@Composable
private fun BigSealButton(
    text: String,
    modifier: Modifier = Modifier,
    enabled: Boolean = true,
    fontSize: Int = 32,
    fill: Color = Red,
    edge: Color = Color(0xFF7C2C21),
    tilt: Float = -1.2f,
    onClick: () -> Unit,
) {
    val source = remember { MutableInteractionSource() }
    val pressed by source.collectIsPressedAsState()
    Box(
        modifier
            .graphicsLayer {
                rotationZ = tilt
                translationY = if (pressed) 3.dp.toPx() else 0f
            }
            .drawBehind {
                val outline = sealOutline(size, text.hashCode(), 9.dp.toPx(), 2.dp.toPx())
                if (!pressed) translate(top = 4.dp.toPx()) { drawPath(outline, edge) }
                drawPath(outline, fill)
            }
            .clickable(source, indication = null, enabled = enabled, role = Role.Button, onClick = onClick),
        contentAlignment = Alignment.Center,
    ) {
        Txt(text, size = fontSize, weight = FontWeight.W600, color = PaperLight, spacing = 0f, maxLines = 1)
    }
}

/** Text on a brushed line rather than in a form box. A first-time player sees "Enter your name". */
@Composable
private fun NameField(
    name: String,
    onName: (String) -> Unit,
    onDone: () -> Unit,
    error: Boolean = false,
    focusRequester: FocusRequester = remember { FocusRequester() },
) {
    val style = TextStyle(
        fontFamily = Cormorant,
        fontSize = 23.sp,
        color = Ink,
        textAlign = TextAlign.Center,
    )
    val source = remember { MutableInteractionSource() }
    val focused by source.collectIsFocusedAsState()
    CompositionLocalProvider(LocalTextSelectionColors provides TextSelectionColors(Ink, Ink.copy(alpha = 0.2f))) {
      BasicTextField(
        value = name,
        onValueChange = onName,
        modifier = Modifier.testTag("name-input").focusRequester(focusRequester).width(230.dp),
        singleLine = true,
        textStyle = style,
        cursorBrush = SolidColor(Ink),
        interactionSource = source,
        keyboardOptions = KeyboardOptions(capitalization = KeyboardCapitalization.Words, imeAction = ImeAction.Done),
        keyboardActions = KeyboardActions(onDone = { onDone() }),
        decorationBox = { field ->
            Box(
                Modifier
                    .drawBehind {
                        val y = size.height - 1.dp.toPx()
                        val stroke = if (focused || error) 1.8.dp.toPx() else 1.2.dp.toPx()
                        val lineColor = if (focused || error) Red else Ink.copy(alpha = 0.45f)
                        drawLine(lineColor, Offset(0f, y), Offset(size.width, y), stroke)
                    }
                    .padding(horizontal = 8.dp, vertical = 8.dp),
                contentAlignment = Alignment.Center,
            ) {
                if (name.isEmpty()) {
                    BasicText(
                        "✎  Enter your name",
                        style = style.copy(color = if (error) Red.copy(alpha = 0.85f) else Ink.copy(alpha = 0.52f)),
                    )
                }
                field()
            }
        },
      )
    }
}

/** A match type, as a card lying on the table. The one you pick lifts and straightens. */
@Composable
private fun TargetChoice(title: String, caption: String, selected: Boolean, tilt: Float, width: Dp, height: Dp, modifier: Modifier, onClick: () -> Unit) {
    Pressable(
        onClick,
        modifier
            .size(width = width, height = height)
            .graphicsLayer {
                rotationZ = if (selected) 0f else tilt
                translationY = if (selected) -4.dp.toPx() else 0f
            }
            .semantics { this.selected = selected },
        shape = RoundedCornerShape(7.dp),
        fill = PaperLight,
        border = if (selected) Red else Ink.copy(alpha = 0.25f),
    ) {
        Column(horizontalAlignment = Alignment.CenterHorizontally) {
            Txt(title, size = 22, weight = if (selected) FontWeight.W600 else FontWeight.W500)
            Txt(caption, size = 15, opacity = 0.65f)
        }
    }
}

// --- Play online search ---

/**
 * Play online's wait, as the server last described it: you at the near side, whoever it has found across
 * and around the table, and empty seats still searching. The seconds count down here between its messages,
 * and nowhere else. [found]: the group is made and the deal is on its way, so there is nothing to press.
 */
@Composable
private fun SearchScreen(controller: GameController, typedName: String, found: Boolean) {
    val search = controller.uiModel.search
    val selfNames = listOf(typedName.trim().ifEmpty { "You" }, memberDisplayName(controller.selfEmail))
    // Once seated the search is gone, and the seats the server gave stand in for it.
    val seats = if (search != null) {
        searchSeats(search.found, search.names, selfNames, search.members, controller.selfEmail)
    } else {
        val members = controller.uiModel.members.filter { it != controller.selfEmail && !it.startsWith("bot-") }
        searchSeats(1 + members.size, members.map { memberDisplayName(it) }, selfNames, members, controller.selfEmail)
    }
    val humans = seats.count { it.name != null }
    var botsAsked by remember { mutableStateOf(false) }
    var now by remember { mutableStateOf(SystemClock.uptimeMillis()) }
    LaunchedEffect(Unit) {
        while (true) {
            now = SystemClock.uptimeMillis()
            delay(250)
        }
    }
    val left = search?.secondsLeft?.let { secondsShown(it, now - controller.searchHeardAt) }

    @Composable
    fun seat(view: Int, modifier: Modifier) {
        val seat = seats.first { it.view == view }
        val name = seat.name
        if (name == null) {
            WaitingSeat(modifier)
        } else {
            // A newcomer sits down; anyone already here stays still on a redraw.
            key(name) {
                val profile = if (seat.self) {
                    playerProfile(controller.selfEmail).copy(displayName = name, avatar = name.take(1).uppercase())
                } else {
                    // the colour they will have at the table comes from their id
                    seat.member?.let { playerProfile(it).copy(displayName = name, avatar = name.take(1).uppercase()) }
                        ?: playerProfile(name)
                }
                TakenSeat(profile, if (seat.self) "you" else null, null, modifier.testTag(if (seat.self) "search-seat-self" else "search-seat-found"))
            }
        }
    }

    PaperScreen(Modifier.testTag("search-screen")) {
        BoxWithConstraints(Modifier.fillMaxSize()) {
            val wide = maxWidth > maxHeight
            val tight = wide && maxHeight < LOBBY_TIGHT
            val ringHeight = (maxHeight - SEARCH_REST).coerceIn(240.dp, 360.dp)
            Column(
                Modifier.verticalScroll(rememberScrollState()).fillMaxWidth().heightIn(min = maxHeight).padding(vertical = if (tight) 4.dp else 10.dp),
                verticalArrangement = Arrangement.Center,
                horizontalAlignment = Alignment.CenterHorizontally,
            ) {
                Txt(if (found) "Table ready" else "Finding players", Modifier.testTag("search-title"), size = if (tight) 22 else 26, weight = FontWeight.W500)
                Txt(
                    if (humans <= 1) "Looking for players online" else "$humans of 4 players found",
                    Modifier.testTag("search-found"),
                    size = if (tight) 15 else 17,
                    opacity = 0.65f,
                )
                Spacer(Modifier.size(if (tight) 2.dp else 8.dp))
                if (wide) {
                    Row(horizontalArrangement = Arrangement.spacedBy(14.dp)) {
                        listOf(3, 2, 1, 0).forEach { seat(it, Modifier) }
                    }
                } else {
                    Box(
                        Modifier.size(width = 330.dp, height = ringHeight).drawBehind {
                            drawOval(
                                Ink.copy(alpha = 0.18f),
                                topLeft = Offset(30.dp.toPx(), 40.dp.toPx()),
                                size = Size(size.width - 60.dp.toPx(), size.height - 80.dp.toPx()),
                                style = Stroke(1.4.dp.toPx(), pathEffect = PathEffect.dashPathEffect(floatArrayOf(7f, 9f))),
                            )
                        },
                    ) {
                        seat(2, Modifier.align(Alignment.TopCenter))
                        seat(3, Modifier.align(Alignment.CenterStart))
                        seat(1, Modifier.align(Alignment.CenterEnd))
                        seat(0, Modifier.align(Alignment.BottomCenter))
                    }
                }
                SearchClock(found, left, Modifier.padding(top = if (tight) 2.dp else 6.dp))
                Txt("Quick match · first to 2", size = if (tight) 14 else 15, opacity = 0.55f)
                Spacer(Modifier.size(if (tight) 4.dp else 10.dp))
                BigSealButton(
                    if (botsAsked && !found) "Starting…" else "Start now",
                    Modifier.testTag("search-bots-now").padding(horizontal = 44.dp).widthIn(max = 330.dp).fillMaxWidth()
                        .height(if (tight) 46.dp else 58.dp)
                        .alpha(if (found || botsAsked) 0.55f else 1f),
                    enabled = !found && !botsAsked,
                    fontSize = if (tight) 22 else 25,
                ) {
                    // one press is enough: the match starting is the answer
                    botsAsked = true
                    controller.playBotsNow()
                }
                Spacer(Modifier.size(if (tight) 0.dp else 6.dp))
                if (!found) LinkButton("Cancel", { controller.cancelSearch() }, Modifier.testTag("search-cancel"), size = 18)
                StatusNote(controller.statusText.takeUnless { it == "Connecting…" || it == "Dealing…" }.orEmpty())
            }
        }
    }
}

/** The seconds until bots fill in, large, with what they mean underneath. */
@Composable
private fun SearchClock(found: Boolean, left: Int?, modifier: Modifier = Modifier) {
    Column(modifier.testTag("search-clock"), horizontalAlignment = Alignment.CenterHorizontally) {
        if (!found && left != null && left > 0) {
            Txt("$left", Modifier.testTag("search-seconds"), size = 44, weight = FontWeight.W500, color = Red, spacing = 0f)
        }
        Txt(
            when {
                found -> "dealing…"
                left == null -> "asking the server…"
                left > 0 -> "second${if (left == 1) "" else "s"} until your table is full"
                else -> "taking seats…"
            },
            size = 15,
            opacity = 0.65f,
            italic = true,
        )
    }
}

/** An empty seat that is still being looked for: a faint ring that breathes. */
@Composable
private fun WaitingSeat(modifier: Modifier) {
    val reduce = LocalReduceMotion.current
    val pulse = rememberInfiniteTransition(label = "waiting-seat")
    val glow by pulse.animateFloat(0.42f, 0.2f, infiniteRepeatable(tween(1_200), RepeatMode.Reverse), label = "glow")
    Column(modifier.width(104.dp).testTag("search-seat-empty"), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.size(72.dp), contentAlignment = Alignment.Center) {
            BrushedEnso(false, Modifier.alpha(if (reduce) 0.32f else glow))
        }
        Txt("searching…", size = 16, opacity = 0.6f, italic = true, maxLines = 1)
    }
}

// --- standings ---

private val SilverRank = Color(0xFF6F625B)
private val BronzeRank = Color(0xFF9E5B3B)

@Composable
private fun StandingsScreen(
    data: StandingsData?,
    window: StandingsWindow,
    loading: Boolean,
    onWindow: (StandingsWindow) -> Unit,
    onClaimName: (String) -> Unit,
    onClose: () -> Unit,
) {
    PaperScreen {
        Panel(Modifier.fillMaxWidth(0.92f).widthIn(max = 460.dp).heightIn(max = 660.dp), padding = 18.dp) {
            Row(
                Modifier.fillMaxWidth(),
                horizontalArrangement = Arrangement.SpaceBetween,
                verticalAlignment = Alignment.CenterVertically,
            ) {
                Txt("Standings", size = 26, weight = FontWeight.W500, align = TextAlign.Start)
                StandingsWindowToggle(window, onWindow)
            }
            Spacer(Modifier.size(12.dp))
            if (data != null) {
                YourStandingCard(data.you, onClaimName)
                Spacer(Modifier.size(10.dp))
            }
            Column(
                Modifier
                    .weight(1f, fill = false)
                    .fillMaxWidth()
                    .alpha(if (loading && data != null) 0.55f else 1f)
                    .verticalScroll(rememberScrollState()),
            ) {
                when {
                    data == null -> Txt(
                        "fetching…",
                        Modifier.fillMaxWidth().padding(vertical = 22.dp),
                        size = 19,
                        opacity = 0.55f,
                        italic = true,
                    )
                    data.rows.isEmpty() -> Txt(
                        if (data.window == StandingsWindow.WEEK) {
                            "No ranked games yet this week — finish a match to claim #1."
                        } else {
                            "No ranked games yet — finish a match to claim #1."
                        },
                        Modifier.fillMaxWidth().padding(vertical = 22.dp, horizontal = 8.dp),
                        size = 18,
                        opacity = 0.6f,
                        italic = true,
                    )
                    else -> {
                        val youInList = data.rows.any { it.isYou }
                        val showPinnedYou = data.you.rank > 0 && !youInList
                        data.rows.forEachIndexed { index, row ->
                            StandingRow(row, last = index == data.rows.lastIndex && !showPinnedYou)
                        }
                        if (showPinnedYou) {
                            Txt(
                                "· · ·",
                                Modifier.fillMaxWidth().padding(vertical = 3.dp),
                                size = 14,
                                opacity = 0.45f,
                                spacing = 4f,
                            )
                            StandingRow(
                                StandingsRow(
                                    rank = data.you.rank,
                                    name = data.you.name,
                                    points = data.you.points,
                                    played = data.you.played,
                                    won = data.you.won,
                                    handsWon = data.you.handsWon,
                                    isYou = true,
                                ),
                                last = true,
                            )
                        }
                    }
                }
            }
            Spacer(Modifier.size(8.dp))
            Txt(
                "Points: +2 hand won · +10 quick / +15 classic match · +5 vs players",
                Modifier.fillMaxWidth(),
                size = 13,
                opacity = 0.56f,
            )
            Spacer(Modifier.size(10.dp))
            PaperButton("Close", onClose, Modifier.testTag("standings-close"))
        }
    }
}

@Composable
private fun StandingsWindowToggle(active: StandingsWindow, onSelect: (StandingsWindow) -> Unit) {
    Row(
        Modifier
            .background(Ink.copy(alpha = 0.08f), RoundedCornerShape(999.dp))
            .border(1.dp, Ink.copy(alpha = 0.14f), RoundedCornerShape(999.dp))
            .padding(3.dp),
        horizontalArrangement = Arrangement.spacedBy(2.dp),
        verticalAlignment = Alignment.CenterVertically,
    ) {
        StandingsTabButton("This Week", active == StandingsWindow.WEEK, "standings-tab-week") {
            if (active != StandingsWindow.WEEK) onSelect(StandingsWindow.WEEK)
        }
        StandingsTabButton("All Time", active == StandingsWindow.ALL, "standings-tab-all") {
            if (active != StandingsWindow.ALL) onSelect(StandingsWindow.ALL)
        }
    }
}

@Composable
private fun StandingsTabButton(label: String, selected: Boolean, tag: String, onClick: () -> Unit) {
    Box(
        Modifier
            .testTag(tag)
            .semantics { this.selected = selected }
            .background(if (selected) PaperLight else Color.Transparent, RoundedCornerShape(999.dp))
            .then(
                if (selected) Modifier.border(1.dp, Ink.copy(alpha = 0.16f), RoundedCornerShape(999.dp))
                else Modifier
            )
            .clickable(role = Role.Tab, onClick = onClick)
            .padding(horizontal = 11.dp, vertical = 5.dp),
        contentAlignment = Alignment.Center,
    ) {
        Txt(
            label,
            size = 15,
            weight = if (selected) FontWeight.W600 else FontWeight.W500,
            color = if (selected) Red else Ink,
            opacity = if (selected) 1f else 0.65f,
        )
    }
}

@Composable
private fun YourStandingCard(you: StandingsYou, onClaimName: (String) -> Unit) {
    val ranked = you.rank > 0
    val accent = if (ranked) Red else Gold.copy(alpha = 0.7f)
    val shape = RoundedCornerShape(6.dp)
    Column(
        Modifier
            .fillMaxWidth()
            .background(PaperDark.copy(alpha = 0.58f), shape)
            .border(1.dp, Ink.copy(alpha = 0.15f), shape)
            .drawBehind {
                drawRect(accent, topLeft = Offset.Zero, size = Size(3.dp.toPx(), size.height))
            }
            .padding(start = 12.dp, end = 12.dp, top = 10.dp, bottom = 10.dp),
        verticalArrangement = Arrangement.spacedBy(8.dp),
    ) {
        Row(
            Modifier.fillMaxWidth(),
            horizontalArrangement = Arrangement.spacedBy(11.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            StandingsMonogram(you.name, size = 36.dp, isYou = you.named)
            Column(Modifier.weight(1f), verticalArrangement = Arrangement.spacedBy(1.dp)) {
                Row(
                    horizontalArrangement = Arrangement.spacedBy(6.dp),
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    Txt(
                        you.name,
                        Modifier.weight(1f, fill = false),
                        size = 19,
                        weight = FontWeight.W600,
                        align = TextAlign.Start,
                        maxLines = 1,
                    )
                    Txt(
                        if (ranked) "#${you.rank}" else "Unranked",
                        size = 14,
                        weight = if (ranked) FontWeight.W600 else FontWeight.W500,
                        color = if (ranked) Red else Ink,
                        opacity = if (ranked) 1f else 0.6f,
                    )
                }
                val subText = when {
                    !you.named -> "Set a name below to appear on the board"
                    you.points == 0 && you.played == 0 && you.handsPlayed == 0 ->
                        "Finish a hand or match to earn your first points"
                    else -> formatStandingsMeta(you.played, you.won, you.handsWon)
                }
                Txt(
                    subText,
                    size = 14,
                    color = if (!you.named) Red else Ink,
                    opacity = if (!you.named) 0.9f else 0.65f,
                    italic = !you.named,
                    align = TextAlign.Start,
                )
            }
            Row(
                horizontalArrangement = Arrangement.spacedBy(3.dp),
                verticalAlignment = Alignment.Bottom,
            ) {
                Txt(
                    "${you.points}",
                    size = 24,
                    weight = FontWeight.W600,
                    color = if (ranked) Red else Ink,
                )
                Txt("pts", Modifier.padding(bottom = 2.dp), size = 13, opacity = 0.62f)
            }
        }
        if (!you.named) {
            InlineNameClaimRow("Pick a name for the board", onClaimName)
        }
    }
}

@Composable
internal fun InlineNameClaimRow(placeholder: String, onSave: (String) -> Unit) {
    var draft by rememberSaveable { mutableStateOf("") }
    val focus = LocalFocusManager.current
    val submit = {
        val clean = draft.trim()
        val low = clean.lowercase()
        if (clean.isNotEmpty() && low != "player" && low != "guest") {
            focus.clearFocus()
            onSave(clean)
        }
    }
    Row(
        Modifier.fillMaxWidth(),
        horizontalArrangement = Arrangement.spacedBy(6.dp),
        verticalAlignment = Alignment.CenterVertically,
    ) {
        val fieldStyle = serif(16, align = TextAlign.Start)
        Box(
            Modifier
                .weight(1f)
                .height(36.dp)
                .background(PaperLight, RoundedCornerShape(5.dp))
                .border(1.dp, Ink.copy(alpha = 0.3f), RoundedCornerShape(5.dp))
                .padding(horizontal = 10.dp),
            contentAlignment = Alignment.CenterStart,
        ) {
            if (draft.isEmpty()) {
                Txt(placeholder, size = 15, opacity = 0.48f, align = TextAlign.Start, maxLines = 1)
            }
            BasicTextField(
                value = draft,
                onValueChange = { draft = it.take(NAME_LIMIT) },
                modifier = Modifier.fillMaxWidth(),
                singleLine = true,
                textStyle = fieldStyle,
                cursorBrush = SolidColor(Ink),
                keyboardOptions = KeyboardOptions(capitalization = KeyboardCapitalization.Words, imeAction = ImeAction.Done),
                keyboardActions = KeyboardActions(onDone = { submit() }),
            )
        }
        Box(
            Modifier
                .height(36.dp)
                .background(Red, RoundedCornerShape(5.dp))
                .clickable(role = Role.Button, onClick = submit)
                .padding(horizontal = 14.dp),
            contentAlignment = Alignment.Center,
        ) {
            Txt("Save", size = 15, weight = FontWeight.W600, color = PaperLight)
        }
    }
}

@Composable
private fun StandingRow(row: StandingsRow, last: Boolean) {
    Column {
        Row(
            Modifier
                .fillMaxWidth()
                .then(
                    if (row.isYou) {
                        Modifier
                            .background(Red.copy(alpha = 0.07f), RoundedCornerShape(4.dp))
                            .drawBehind {
                                drawRect(Red, topLeft = Offset.Zero, size = Size(3.dp.toPx(), size.height))
                            }
                            .padding(start = 9.dp, end = 6.dp, top = 8.dp, bottom = 8.dp)
                    } else {
                        Modifier.padding(horizontal = 6.dp, vertical = 8.dp)
                    }
                ),
            horizontalArrangement = Arrangement.spacedBy(10.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            StandingsRankBadge(row.rank)
            StandingsMonogram(row.name, size = 30.dp, isYou = row.isYou)
            Column(Modifier.weight(1f), verticalArrangement = Arrangement.spacedBy(1.dp)) {
                Row(
                    horizontalArrangement = Arrangement.spacedBy(6.dp),
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    Txt(
                        row.name,
                        Modifier.weight(1f, fill = false),
                        size = 18,
                        weight = if (row.rank <= 3 || row.isYou) FontWeight.W600 else FontWeight.W500,
                        align = TextAlign.Start,
                        maxLines = 1,
                    )
                    if (row.isYou) {
                        Box(
                            Modifier
                                .background(Red.copy(alpha = 0.12f), RoundedCornerShape(999.dp))
                                .padding(horizontal = 6.dp, vertical = 1.dp),
                        ) {
                            Txt("YOU", size = 11, weight = FontWeight.W600, color = Red, spacing = 0.6f)
                        }
                    }
                }
                Txt(
                    formatStandingsMeta(row.played, row.won, row.handsWon),
                    size = 14,
                    opacity = 0.64f,
                    align = TextAlign.Start,
                    maxLines = 1,
                )
            }
            Row(
                horizontalArrangement = Arrangement.spacedBy(3.dp),
                verticalAlignment = Alignment.Bottom,
            ) {
                Txt("${row.points}", size = 21, weight = FontWeight.W600)
                Txt("pts", Modifier.padding(bottom = 2.dp), size = 13, opacity = 0.6f)
            }
        }
        if (!last) Hairline()
    }
}

@Composable
private fun StandingsRankBadge(rank: Int) {
    val (bg, stroke, textColor) = when (rank) {
        1 -> Triple(Gold.copy(alpha = 0.16f), Gold.copy(alpha = 0.6f), Color(0xFF705421))
        2 -> Triple(SilverRank.copy(alpha = 0.14f), SilverRank.copy(alpha = 0.45f), Color(0xFF544943))
        3 -> Triple(BronzeRank.copy(alpha = 0.14f), BronzeRank.copy(alpha = 0.48f), Color(0xFF84492B))
        else -> Triple(Color.Transparent, Color.Transparent, Ink.copy(alpha = 0.55f))
    }
    Box(
        Modifier
            .size(26.dp)
            .background(bg, CircleShape)
            .then(if (rank in 1..3) Modifier.border(1.dp, stroke, CircleShape) else Modifier),
        contentAlignment = Alignment.Center,
    ) {
        Txt("$rank", size = 15, weight = FontWeight.W600, color = textColor)
    }
}

@Composable
private fun StandingsMonogram(name: String, size: Dp, isYou: Boolean) {
    val accent = if (isYou) Red else standingsAccentColor(name)
    val initial = name.firstOrNull()?.uppercaseChar()?.toString() ?: "•"
    Box(
        Modifier
            .size(size)
            .background(if (isYou) Red.copy(alpha = 0.06f) else PaperLight, CircleShape)
            .border(1.5.dp, accent, CircleShape),
        contentAlignment = Alignment.Center,
    ) {
        Txt(initial, size = if (size >= 34.dp) 18 else 15, weight = FontWeight.W600, color = accent)
    }
}

private fun standingsAccentColor(name: String): Color {
    var hash = 0
    for (ch in name.lowercase()) hash = hash * 31 + ch.code
    val hue = ((hash and 0x7FFFFFFF) % 360).toFloat()
    return Color.hsl(hue, 0.28f, 0.40f)
}

private fun formatStandingsMeta(played: Int, won: Int, handsWon: Int): String {
    val handsLabel = if (handsWon == 1) "1 hand" else "$handsWon hands"
    if (played <= 0) {
        return if (handsWon > 0) "$handsLabel won" else "No matches yet"
    }
    val lost = maxOf(0, played - won)
    val pct = (won * 100 + played / 2) / played
    return if (handsWon > 0) "$won" + "W – ${lost}L · $pct% · $handsLabel"
    else "$won" + "W – ${lost}L · $pct%"
}

@Composable
private fun Hairline() {
    Box(Modifier.fillMaxWidth().size(width = 0.dp, height = 1.dp).background(Ink.copy(alpha = 0.12f)))
}

// --- how to play ---

/**
 * Compact 3-card visual quick guide (Cards → Bid → Play) — designed to scan in 5 seconds with no scrolling.
 */
@Composable
private fun HowToPlayOverlay(onClose: () -> Unit) {
    val context = LocalContext.current
    val dismissSource = remember { MutableInteractionSource() }
    var step by rememberSaveable { mutableStateOf(0) }
    val stepTitles = listOf("Cards", "Bid", "Play")

    Box(Modifier.fillMaxSize(), contentAlignment = Alignment.Center) {
        // Scrim sits as a sibling behind the panel so taps inside the panel never dismiss it.
        Box(
            Modifier
                .fillMaxSize()
                .background(Ink.copy(alpha = 0.34f))
                .clickable(dismissSource, indication = null, onClick = onClose),
        )
        Box(
            Modifier
                .fillMaxSize()
                .windowInsetsPadding(MenuInsets)
                .padding(vertical = 16.dp),
            contentAlignment = Alignment.Center,
        ) {
            Panel(
                Modifier
                    .fillMaxWidth(0.90f)
                    .widthIn(max = 390.dp)
                    .testTag("help-panel"),
                fill = PaperLight,
                padding = 18.dp,
                entering = true,
            ) {
                Txt("How to play", size = 24, weight = FontWeight.W500)
                Spacer(Modifier.size(10.dp))
                // Tappable 3-step switcher pill
                Row(
                    Modifier
                        .background(Ink.copy(alpha = 0.07f), RoundedCornerShape(999.dp))
                        .border(1.dp, Ink.copy(alpha = 0.13f), RoundedCornerShape(999.dp))
                        .padding(3.dp),
                    horizontalArrangement = Arrangement.spacedBy(2.dp),
                ) {
                    stepTitles.forEachIndexed { idx, label ->
                        val active = step == idx
                        Box(
                            Modifier
                                .testTag("help-step-$idx")
                                .background(if (active) PaperLight else Color.Transparent, RoundedCornerShape(999.dp))
                                .then(
                                    if (active) Modifier.border(1.dp, Ink.copy(alpha = 0.16f), RoundedCornerShape(999.dp))
                                    else Modifier
                                )
                                .clickable(role = Role.Tab) { step = idx }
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
                Spacer(Modifier.size(16.dp))
                Box(
                    Modifier
                        .fillMaxWidth()
                        .heightIn(min = 218.dp),
                    contentAlignment = Alignment.Center,
                ) {
                    AnimatedContent(
                        targetState = step,
                        transitionSpec = { fadeIn(tween(180)) togetherWith fadeOut(tween(140)) },
                        label = "help-step",
                    ) { current ->
                        when (current) {
                            0 -> HelpCardsStep()
                            1 -> HelpBidStep()
                            else -> HelpPlayStep(onFullRules = { openFullRules(context) })
                        }
                    }
                }
                Spacer(Modifier.size(14.dp))
                Hairline()
                Spacer(Modifier.size(12.dp))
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
                    Row(horizontalArrangement = Arrangement.spacedBy(6.dp), verticalAlignment = Alignment.CenterVertically) {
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

@Composable
private fun HelpCardsStep() {
    val atlas = rememberCardAtlas()
    // J♠ (3), 9♦ (2), A♥ (1), 10♣ (1)
    val pointCards = listOf(
        Triple(3, 0, "3 pts"),
        Triple(1, 1, "2 pts"),
        Triple(0, 2, "1 pt"),
        Triple(2, 3, "1 pt"),
    )
    Column(
        Modifier.fillMaxWidth(),
        horizontalAlignment = Alignment.CenterHorizontally,
        verticalArrangement = Arrangement.spacedBy(12.dp),
    ) {
        Row(
            Modifier.fillMaxWidth(),
            horizontalArrangement = Arrangement.spacedBy(10.dp, Alignment.CenterHorizontally),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            pointCards.forEach { (suit, rank, pts) ->
                Column(
                    horizontalAlignment = Alignment.CenterHorizontally,
                    verticalArrangement = Arrangement.spacedBy(6.dp),
                ) {
                    if (atlas != null) {
                        AtlasCard(atlas, suit, rank, Modifier.size(width = 58.dp, height = 84.dp))
                    } else {
                        Box(
                            Modifier
                                .size(width = 58.dp, height = 84.dp)
                                .background(PaperDark, RoundedCornerShape(5.dp))
                                .border(1.dp, Ink.copy(alpha = 0.2f), RoundedCornerShape(5.dp)),
                        )
                    }
                    Box(
                        Modifier
                            .background(Red.copy(alpha = 0.10f), RoundedCornerShape(999.dp))
                            .padding(horizontal = 8.dp, vertical = 2.dp),
                    ) {
                        Txt(pts, size = 13, weight = FontWeight.W600, color = Red)
                    }
                }
            }
        }
        Txt(
            "28 points in the deck — K, Q, 8, 7 are worth 0.",
            size = 16,
            weight = FontWeight.W500,
        )
        Txt(
            "4 players, 2 teams. Your partner sits opposite you.",
            size = 15,
            opacity = 0.7f,
        )
    }
}

@Composable
private fun HelpBidStep() {
    Column(
        Modifier.fillMaxWidth(),
        horizontalAlignment = Alignment.CenterHorizontally,
        verticalArrangement = Arrangement.spacedBy(12.dp),
    ) {
        Row(
            Modifier.fillMaxWidth(),
            horizontalArrangement = Arrangement.spacedBy(6.dp, Alignment.CenterHorizontally),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            HelpMiniTile("4", "cards dealt", Modifier.weight(1f))
            Txt("→", size = 16, opacity = 0.4f)
            HelpMiniTile("16–28", "bid points", Modifier.weight(1f), accent = Red)
            Txt("→", size = 16, opacity = 0.4f)
            HelpMiniTile("? ♥\uFE0E", "secret trump", Modifier.weight(1f), accent = Red)
        }
        Txt(
            "Bid how many points your team will take.",
            size = 16,
            weight = FontWeight.W500,
        )
        Txt(
            "The highest bidder hides the trump suit, then the last 4 cards are dealt.",
            size = 15,
            opacity = 0.7f,
        )
    }
}

@Composable
private fun HelpPlayStep(onFullRules: () -> Unit) {
    Column(
        Modifier.fillMaxWidth(),
        horizontalAlignment = Alignment.CenterHorizontally,
        verticalArrangement = Arrangement.spacedBy(10.dp),
    ) {
        HelpCalloutRow(
            title = "Can’t follow suit?",
            body = "Tap Reveal trump to open trumping. Trumps beat every other suit.",
            highlight = "Reveal trump",
        )
        HelpCalloutRow(
            title = "Make your bid to score",
            body = "+1 under 20 (+2 on 20+). Miss and lose points. Quick to 2 · Classic to 6.",
            highlight = null,
        )
        LinkButton(
            "Full rules, with examples",
            onFullRules,
            Modifier.testTag("help-full-rules"),
            size = 15,
        )
    }
}

@Composable
private fun HelpMiniTile(big: String, label: String, modifier: Modifier = Modifier, accent: Color = Ink) {
    val shape = RoundedCornerShape(8.dp)
    Column(
        modifier
            .background(PaperDark.copy(alpha = 0.62f), shape)
            .border(1.dp, Ink.copy(alpha = 0.14f), shape)
            .padding(vertical = 14.dp, horizontal = 4.dp),
        horizontalAlignment = Alignment.CenterHorizontally,
        verticalArrangement = Arrangement.spacedBy(4.dp),
    ) {
        Txt(big, size = 21, weight = FontWeight.W600, color = accent, maxLines = 1)
        Txt(label, size = 13, opacity = 0.68f, maxLines = 1)
    }
}

@Composable
private fun HelpCalloutRow(title: String, body: String, highlight: String?) {
    val shape = RoundedCornerShape(8.dp)
    val annotated = buildAnnotatedString {
        val idx = if (highlight != null) body.indexOf(highlight) else -1
        if (highlight != null && idx >= 0) {
            append(body.substring(0, idx))
            withStyle(SpanStyle(fontWeight = FontWeight.W600, color = Red)) { append(highlight) }
            append(body.substring(idx + highlight.length))
        } else {
            append(body)
        }
    }
    Column(
        Modifier
            .fillMaxWidth()
            .background(PaperDark.copy(alpha = 0.55f), shape)
            .border(1.dp, Ink.copy(alpha = 0.13f), shape)
            .padding(horizontal = 12.dp, vertical = 10.dp),
        verticalArrangement = Arrangement.spacedBy(2.dp),
    ) {
        Txt(title, size = 16, weight = FontWeight.W600, align = TextAlign.Start)
        BasicText(
            text = annotated,
            style = serif(size = 15, spacing = 0.2f, align = TextAlign.Start).copy(lineHeight = 20.sp),
        )
    }
}

// --- connecting ---

@Composable
private fun ConnectingScreen(controller: GameController) {
    PaperScreen {
        Stack(gap = 14.dp) {
            Txt("28", size = 64, weight = FontWeight.W500, spacing = 4f)
            StatusNote(controller.statusText.ifEmpty { "Connecting…" })
            LinkButton("back", { controller.goHome() }, Modifier.testTag("connecting-back"))
        }
    }
}

// --- lobby ---

/** People and bots sit down at the table instead of joining a list. You're always at the near side. */
@Composable
private fun LobbyScreen(controller: GameController, shareInvite: (String) -> Unit) {
    val model = controller.uiModel
    val kind = if (model.matchTarget == 2) "Quick" else "Classic"
    val full = model.members.size == 4
    // Going round from our own seat, as the deal will. Before the server has seated anyone it's only us.
    val table = model.lobbySeats ?: listOf(controller.selfEmail, null, null, null)
    val me = table.indexOf(controller.selfEmail).coerceAtLeast(0)
    val around = List(4) { table[(me + it) % 4] }
    val host = model.members.lastOrNull()
    // A tap shows at once, and asks only once, however slow the answer is.
    var asked by remember { mutableStateOf(emptySet<Int>()) }
    LaunchedEffect(model.members.size) { asked = emptySet() }

    @Composable
    fun seat(view: Int, modifier: Modifier) {
        val member = around[view]
        if (member == null) {
            val number = (me + view) % 4
            OpenSeat(model.isHost, !full, number in asked, modifier) {
                if (number !in asked) {
                    asked = asked + number
                    controller.addBot(number)
                }
            }
        } else {
            TakenSeat(
                playerProfile(member, model.members),
                when {
                    member == controller.selfEmail -> "you"
                    member == host -> "host"
                    else -> null
                },
                if (model.isHost && member != controller.selfEmail) ({ controller.kick(member) }) else null,
                modifier,
            )
        }
    }

    PaperScreen {
        BoxWithConstraints(Modifier.fillMaxSize()) {
            val wide = maxWidth > maxHeight
            // A phone on its side has to fit it all, down to the links, without scrolling.
            val tight = wide && maxHeight < LOBBY_TIGHT
            val ringHeight = (maxHeight - LOBBY_REST).coerceIn(300.dp, 400.dp)
            // Centred when it fits, as on a tall phone, and scrolling when it doesn't.
            Column(
                Modifier.verticalScroll(rememberScrollState()).fillMaxWidth().heightIn(min = maxHeight).padding(vertical = if (tight) 4.dp else 10.dp),
                verticalArrangement = Arrangement.Center,
                horizontalAlignment = Alignment.CenterHorizontally,
            ) {
                Txt(model.roomName.orEmpty(), Modifier.padding(horizontal = 20.dp), size = if (tight) 22 else 26, weight = FontWeight.W500, maxLines = 1)
                Txt("$kind, first to ${model.matchTarget}", size = if (tight) 15 else 17, opacity = 0.65f)
                Spacer(Modifier.size(if (tight) 2.dp else 8.dp))
                if (wide) {
                    Row(horizontalArrangement = Arrangement.spacedBy(14.dp)) {
                        listOf(3, 2, 1, 0).forEach { seat(it, Modifier) }
                    }
                } else {
                    Box(
                        Modifier.size(width = 330.dp, height = ringHeight).drawBehind {
                            drawOval(
                                Ink.copy(alpha = 0.18f),
                                topLeft = Offset(30.dp.toPx(), 40.dp.toPx()),
                                size = Size(size.width - 60.dp.toPx(), size.height - 80.dp.toPx()),
                                style = Stroke(1.4.dp.toPx(), pathEffect = PathEffect.dashPathEffect(floatArrayOf(7f, 9f))),
                            )
                        },
                    ) {
                        seat(2, Modifier.align(Alignment.TopCenter))
                        seat(3, Modifier.align(Alignment.CenterStart))
                        seat(1, Modifier.align(Alignment.CenterEnd))
                        seat(0, Modifier.align(Alignment.BottomCenter))
                    }
                }
                Spacer(Modifier.size(if (tight) 4.dp else 10.dp))
                if (model.isHost) {
                    if (full) {
                        BigSealButton("Start the hand", Modifier.testTag("start-game").padding(horizontal = 44.dp).widthIn(max = 330.dp).fillMaxWidth().height(if (tight) 46.dp else 62.dp), fontSize = if (tight) 24 else 28) {
                            controller.startGame()
                        }
                    } else {
                        Txt("Waiting for ${4 - model.members.size} more", Modifier.testTag("start-game"), size = 21, opacity = 0.6f)
                    }
                } else {
                    Txt("Waiting for the host to start", size = 21, opacity = 0.6f)
                }
                Spacer(Modifier.size(if (tight) 0.dp else 6.dp))
                Row(horizontalArrangement = Arrangement.spacedBy(18.dp), verticalAlignment = Alignment.CenterVertically) {
                    LinkButton("Share invite link", { model.roomName?.let(shareInvite) }, Modifier.testTag("invite-button"), size = 18)
                    LinkButton(if (model.isHost) "Close table" else "Leave table", { controller.leaveTable() }, Modifier.testTag("leave-table"), size = 18)
                }
                // The hint above already says what the host does next.
                StatusNote(controller.statusText.takeUnless { it.startsWith("Your table is ready") }.orEmpty())
            }
        }
    }
}

@Composable
private fun OpenSeat(canFill: Boolean, open: Boolean, waiting: Boolean, modifier: Modifier, onFill: () -> Unit) {
    val body = if (canFill && open) modifier.testTag("add-bot").clickable(role = Role.Button, onClick = onFill) else modifier
    Column(body.width(104.dp), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.size(72.dp), contentAlignment = Alignment.Center) {
            BrushedEnso(false, Modifier.alpha(0.42f))
            Txt(if (waiting) "…" else "+", size = 30, opacity = 0.6f, spacing = 0f)
        }
        Txt(if (waiting) "Seating…" else "Empty", size = 17, opacity = 0.7f, maxLines = 1)
        if (canFill && !waiting) Txt("add a bot", size = 14, opacity = 0.6f, maxLines = 1)
    }
}

@Composable
private fun TakenSeat(profile: PlayerProfile, tag: String?, onKick: (() -> Unit)?, modifier: Modifier) {
    val reduce = LocalReduceMotion.current
    val arrive = remember { Animatable(if (reduce) 1f else 0.2f) }
    LaunchedEffect(Unit) {
        if (!reduce) {
            arrive.animateTo(1.14f, tween(230))
            arrive.animateTo(1f, tween(130))
        }
    }
    Column(modifier.width(104.dp), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(
            Modifier.size(72.dp).graphicsLayer {
                scaleX = arrive.value
                scaleY = arrive.value
            },
            contentAlignment = Alignment.Center,
        ) {
            BrushedEnso(false)
            if (profile.isBot) {
                BasicText(profile.avatar, style = TextStyle(fontSize = 28.sp, color = Color.Black))
            } else {
                Txt(profile.avatar, size = 26, weight = FontWeight.W600, color = accentColor(profile.accent), spacing = 0f)
            }
        }
        Txt(profile.displayName, size = 17, maxLines = 1)
        if (tag != null) Txt(tag, size = 14, opacity = 0.6f, maxLines = 1)
        if (onKick != null) {
            Box(Modifier.size(40.dp).testTag("kick").clickable(role = Role.Button, onClick = onKick), contentAlignment = Alignment.Center) {
                Box(Modifier.size(22.dp).border(1.dp, Red.copy(alpha = 0.4f), CircleShape), contentAlignment = Alignment.Center) {
                    BasicText("✕", style = TextStyle(color = Red, fontSize = 12.sp))
                }
            }
        }
    }
}

/** PlayerProfile's accents are CSS colours: `#rrggbb` for bots, `hsl(h s% l%)` for people. */
internal fun accentColor(css: String): Color {
    if (css.startsWith("#")) return Color(android.graphics.Color.parseColor(css))
    val parts = css.removePrefix("hsl(").removeSuffix(")").split(' ').map { it.removeSuffix("%").toFloatOrNull() }
    val hue = parts.getOrNull(0) ?: return Ink
    val saturation = parts.getOrNull(1) ?: return Ink
    val lightness = parts.getOrNull(2) ?: return Ink
    return Color.hsl(hue, saturation / 100f, lightness / 100f)
}

// --- holding screens ---

/** Deliberately not the start screen: its actions could fork a second game under the same identity. */
@Composable
private fun ReconnectingScreen(controller: GameController) {
    val pulse = rememberInfiniteTransition(label = "reconnect")
    val titleAlpha by pulse.animateFloat(1f, 0.45f, infiniteRepeatable(tween(1_100), RepeatMode.Reverse), label = "title")
    PaperScreen(Modifier.testTag("reconnecting-screen")) {
        Panel(Modifier.fillMaxWidth(0.86f).widthIn(max = 420.dp).verticalScroll(rememberScrollState())) {
            Txt("Connection lost", Modifier.alpha(titleAlpha), size = 22, weight = FontWeight.W500)
            Spacer(Modifier.size(10.dp))
            Txt("Your match is still running — getting you back to the table…", size = 19, opacity = 0.85f)
            Spacer(Modifier.size(14.dp))
            PaperButton("Abandon the match", { controller.abandonInterrupted() }, Modifier.testTag("reconnecting-abandon"), color = Red)
        }
    }
}

/**
 * A newer version on the Play Store, shown as a clear elevated paper card with a filled primary button
 * so players immediately notice it's tappable. Never shown in a match; stays visible on the start screen
 * until updated. Once downloaded, a green "Restart to update" button installs it.
 */
@Composable
private fun UpdateNote(controller: GameController, compact: Boolean) {
    val offer = controller.updateOffer
    if (offer == UpdateOffer.NONE) return
    val accent = if (offer == UpdateOffer.READY) Green else Red
    val pulse = if (offer == UpdateOffer.DOWNLOADING) {
        val transition = rememberInfiniteTransition(label = "update-download")
        transition.animateFloat(
            initialValue = 0.35f,
            targetValue = 1f,
            animationSpec = infiniteRepeatable(tween(700), RepeatMode.Reverse),
            label = "dot",
        ).value
    } else 1f

    Spacer(Modifier.size(if (compact) 8.dp else 14.dp))
    Panel(
        Modifier
            .testTag("update-note")
            .padding(horizontal = if (compact) 16.dp else 24.dp)
            .widthIn(max = 360.dp)
            .fillMaxWidth(),
        borderColor = accent.copy(alpha = 0.42f),
        padding = if (compact) 12.dp else 16.dp,
        entering = true,
    ) {
        Row(
            horizontalArrangement = Arrangement.spacedBy(8.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            Box(Modifier.size(8.dp).alpha(pulse).background(accent, CircleShape))
            Txt(
                when (offer) {
                    UpdateOffer.READY -> "Update ready to install"
                    UpdateOffer.DOWNLOADING -> "Downloading update…"
                    else -> "New update available"
                },
                size = if (compact) 17 else 19,
                weight = FontWeight.W600,
                color = accent,
            )
        }
        Spacer(Modifier.size(4.dp))
        Txt(
            when (offer) {
                UpdateOffer.READY -> "Restart now to switch to the new version."
                UpdateOffer.DOWNLOADING -> "You can keep playing while it finishes."
                else -> "Tap below to get the latest version of 28."
            },
            size = if (compact) 15 else 16,
            opacity = 0.78f,
        )
        when (offer) {
            UpdateOffer.AVAILABLE -> {
                Spacer(Modifier.size(if (compact) 10.dp else 12.dp))
                Pressable(
                    onClick = { controller.startUpdate?.invoke() },
                    modifier = Modifier.testTag("update-now").heightIn(min = 44.dp),
                    shape = RoundedCornerShape(8.dp),
                    fill = Red,
                    border = Color(0xFF7C2C21),
                ) {
                    Txt(
                        "Update now",
                        Modifier.padding(horizontal = 24.dp, vertical = 8.dp),
                        size = if (compact) 17 else 18,
                        weight = FontWeight.W600,
                        color = PaperLight,
                        spacing = 0.6f,
                    )
                }
            }
            UpdateOffer.READY -> {
                Spacer(Modifier.size(if (compact) 10.dp else 12.dp))
                Pressable(
                    onClick = { controller.finishUpdate?.invoke() },
                    modifier = Modifier.testTag("update-restart").heightIn(min = 44.dp),
                    shape = RoundedCornerShape(8.dp),
                    fill = Green,
                    border = Green,
                ) {
                    Txt(
                        "Restart to update",
                        Modifier.padding(horizontal = 22.dp, vertical = 8.dp),
                        size = if (compact) 17 else 18,
                        weight = FontWeight.W600,
                        color = PaperLight,
                        spacing = 0.6f,
                    )
                }
            }
            else -> {}
        }
    }
}

@Composable
private fun UpdateRequiredScreen() {
    val context = LocalContext.current
    PaperScreen(Modifier.testTag("update-screen")) {
        Stack(Modifier.verticalScroll(rememberScrollState()).padding(horizontal = 28.dp), gap = 12.dp) {
            Txt("28", size = 64, weight = FontWeight.W500, spacing = 4f)
            Txt("Time to update", size = 24, weight = FontWeight.W500)
            Txt("This version of the game can no longer reach the tables. Update it to keep playing.", size = 19, opacity = 0.8f)
            Spacer(Modifier.size(6.dp))
            PaperButton("Open the store", { openStore(context) }, Modifier.testTag("update-store"), size = 19, spacing = 1f, horizontal = 30.dp)
        }
    }
}

/**
 * For a phone whose GPU can't run the table, found before SDL starts (GameActivity). The game itself still
 * runs in the browser. [reason] is the check's short answer, shown small so a player can pass it on.
 */
@Composable
internal fun UnsupportedScreen(reason: String, onPlayInBrowser: () -> Unit) {
    Box(Modifier.fillMaxSize().semantics { testTagsAsResourceId = true }) {
        PaperScreen(Modifier.testTag("unsupported-screen")) {
            // SDL never starts here, so the system bars stay up, over the paper.
            Stack(Modifier.windowInsetsPadding(WindowInsets.systemBars).verticalScroll(rememberScrollState()).padding(horizontal = 28.dp), gap = 12.dp) {
                Txt("28", size = 64, weight = FontWeight.W500, spacing = 4f)
                Txt("This phone can't run the table yet", size = 24, weight = FontWeight.W500)
                Txt("You can play the same game in your browser.", size = 19, opacity = 0.8f)
                Spacer(Modifier.size(6.dp))
                PaperButton(
                    "Play in browser", onPlayInBrowser, Modifier.testTag("unsupported-browser"),
                    size = 19, spacing = 1f, horizontal = 30.dp,
                )
                Spacer(Modifier.size(10.dp))
                Txt(reason, Modifier.testTag("unsupported-reason"), size = 13, opacity = 0.55f)
            }
        }
    }
}

private fun openStore(context: Context) {
    fun open(link: String): Boolean = try {
        context.startActivity(Intent(Intent.ACTION_VIEW, Uri.parse(link)))
        true
    } catch (_: ActivityNotFoundException) {
        false
    }
    // Phones without a store app still have a browser.
    val id = BuildConfig.APPLICATION_ID
    if (!open("market://details?id=$id")) open("https://play.google.com/store/apps/details?id=$id")
}
