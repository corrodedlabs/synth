package dev.synth.app.ui

import dev.synth.core.seatsNote
import android.content.ActivityNotFoundException
import android.content.Context
import android.content.Intent
import android.net.Uri
import android.os.SystemClock
import android.view.inputmethod.InputMethodManager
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
import androidx.compose.foundation.layout.ColumnScope
import androidx.compose.foundation.layout.FlowRow
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.absoluteOffset
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.captionBar
import androidx.compose.foundation.layout.displayCutout
import androidx.compose.foundation.layout.ime
import androidx.compose.foundation.layout.union
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.requiredHeight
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
import androidx.compose.ui.graphics.TransformOrigin
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.layout.Layout
import androidx.compose.ui.layout.layout
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.SolidColor
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.focus.focusRequester
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalFocusManager
import androidx.compose.ui.platform.LocalView
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.paneTitle
import androidx.compose.ui.semantics.selected
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.testTagsAsResourceId
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.input.ImeAction
import androidx.compose.ui.text.input.KeyboardCapitalization
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.BuildConfig
import dev.synth.app.GameController
import dev.synth.app.UpdateOffer
import dev.synth.core.GamePhase
import dev.synth.core.PlayerProfile
import dev.synth.core.SessionPlace
import dev.synth.core.StandingsData
import dev.synth.core.StandingsRow
import dev.synth.core.StandingsWindow
import dev.synth.core.StandingsYou
import dev.synth.core.NAME_LIMIT
import dev.synth.core.firstCharacters
import dev.synth.core.initial
import dev.synth.core.isRealName
import dev.synth.core.searchSeats
import dev.synth.core.secondsShown
import dev.synth.core.playerProfile
import kotlinx.coroutines.delay

private val SIDEWAYS_HEIGHT = 620.dp   // a window wider than this tall and shorter than this is a phone on its side
private val SIDEWAYS_WIDTH = 480.dp    // narrower than this, it's a portrait phone with its keyboard up
private val BUTTON_WIDTH = 330.dp
private val NAME_WIDTH = 280.dp
private val LINK_HEIGHT = 44.dp        // a LinkButton
private val TORN_EDGE = 8.dp           // how far a big button's paper reaches below its box
private const val MAX_FONT_SCALE = 1.3f
private val SEATS_IN_ROW = 540.dp      // a window shorter than this has no room for a ring of seats
private val SEATS_TIGHT = 420.dp       // and one shorter than this has to squeeze a row of them to fit
private val SEAT_WIDTH = 140.dp        // the longest name fits in it, a little smaller
private val SEAT_HEIGHT = 110.dp       // the ring, the name and the line under it
private val KICK_HEIGHT = 40.dp        // the host's button to remove a player, under the seat
private val SEARCH_REST = 310.dp       // the search screen's title, clock and buttons, beside its ring of seats in portrait
private val STANDINGS_LOWEST = 300.dp  // less than this, left by the keyboard, has no room for a list under the name box
private val STANDINGS_TABS = listOf("This Week" to "standings-tab-week", "All Time" to "standings-tab-all")  // in StandingsWindow's order
private val LOBBY_REST = 240.dp        // the lobby's title, button, links and note, beside its ring of seats in portrait

/**
 * Everything above the table. Only the menus and real panels take touches: during play nothing here is
 * full screen, so a tap that lands on no panel reaches the SDL surface below.
 */
@OptIn(ExperimentalComposeUiApi::class)
@Composable
fun GameScreens(controller: GameController, backLayers: BackLayers, shareInvite: (String) -> Unit) {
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

    // A keyboard that is up while the window changes size (a fold, a split screen) outlives the name box, and would
    // stay over the search and the bids. Compose can't put it away: the box it was for is gone.
    val view = LocalView.current
    val started = phase != GamePhase.IDLE
    LaunchedEffect(started) {
        if (started) view.context.getSystemService(InputMethodManager::class.java).hideSoftInputFromWindow(view.windowToken, 0)
    }

    // The seats, notes and panels are laid out around a size of type, and past this they run into each other.
    val density = LocalDensity.current
    val capped = if (density.fontScale > MAX_FONT_SCALE) Density(density.density, MAX_FONT_SCALE) else density
    CompositionLocalProvider(LocalReduceMotion provides controller.reduceMotion, LocalDensity provides capped, LocalBackLayers provides backLayers, LocalReader provides rememberReader()) {
    val helpShows = showingHelp && controller.updateRequiredVersion == null && controller.returningTo == null && controller.playingElsewhere == null
    // Where a screen reader carries on when the start screen comes back.
    var sawStandings by remember { mutableStateOf(false) }
    val card = controller.playersView.card
    Box(Modifier.fillMaxSize().semantics { testTagsAsResourceId = true }) {
        Box(Modifier.fillMaxSize().behind(helpShows || card != null)) {
        when {
            controller.updateRequiredVersion != null -> UpdateRequiredScreen()
            controller.playingElsewhere != null -> PlayingElsewhereScreen(controller)
            controller.returningTo != null -> ReconnectingScreen(controller)
            standings != null || fetchingStandings -> StandingsScreen(
                data = standings,
                window = controller.standingsWindow,
                loading = controller.standingsLoading,
                failed = controller.standingsFailed,
                onWindow = { next -> controller.showStandings(name, next) },
                onClaimName = { claimed ->
                    name = firstCharacters(claimed, NAME_LIMIT)
                    controller.claimPlayerName(name, refreshStandings = true)
                },
                onClose = {
                    fetchingStandings = false
                    sawStandings = true
                    controller.closeStandings()
                },
            )
            // The table on the start screen is where the people tapped there sit down.
            phase == GamePhase.IDLE || (controller.playersView.open && !controller.shuffling && !controller.uiModel.online &&
                (phase == GamePhase.CONNECTING || phase == GamePhase.LOBBY)) -> StartScreen(
                controller,
                name,
                onName = {
                    val clipped = firstCharacters(it, NAME_LIMIT)
                    name = clipped
                    controller.updatePlayerName(clipped)
                },
                onStandings = {
                    fetchingStandings = true
                    controller.showStandings(name, StandingsWindow.WEEK)
                },
                onHelp = { showingHelp = true },
                helpOpen = helpShows,
                fromStandings = sawStandings,
            )
            phase == GamePhase.CONNECTING -> ConnectingScreen(controller)
            // Play online seated us: no lobby, the deal is on its way.
            // The dealer's shuffle before the first deal shows on the table itself.
            phase == GamePhase.LOBBY && controller.shuffling -> PlayOverlay(controller, helpShows, onHelp = { showingHelp = true })
            phase == GamePhase.SEARCHING || (phase == GamePhase.LOBBY && controller.uiModel.online) ->
                SearchScreen(controller, name, found = phase == GamePhase.LOBBY)
            phase == GamePhase.LOBBY -> LobbyScreen(controller, shareInvite)
            else -> PlayOverlay(controller, helpShows, onHelp = { showingHelp = true })
        }
        }
        if (helpShows) {
            HowToPlayOverlay(onClose = { showingHelp = false })
        }
        if (card != null) key(card) { InviteCardOverlay(controller, card) }
        controller.inviteNote?.let { note ->
            Panel(
                Modifier.align(Alignment.TopCenter).windowInsetsPadding(MenuInsets).padding(top = 64.dp, start = 20.dp, end = 20.dp)
                    .widthIn(max = 360.dp).testTag("invite-note"),
                fill = PaperLight,
                padding = 12.dp,
                entering = true,
            ) { Txt(note, size = 17) }
        }
    }
    }
}

// The caption bar is the window handle Android draws at the top of a tablet's screen. Phones report none.
internal val MenuInsets: WindowInsets
    @Composable get() = WindowInsets.displayCutout.union(WindowInsets.captionBar).union(WindowInsets.ime)

/** Opaque paper for the menus, scrolled when a short screen or the keyboard leaves too little room. */
@Composable
internal fun PaperScreen(title: String, modifier: Modifier = Modifier, content: @Composable () -> Unit) {
    Box(
        modifier
            .semantics { paneTitle = title }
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

private fun isValidPlayerName(name: String): Boolean = name.trim().isNotEmpty()

/**
 * The way in is a table with your seat waiting at it. Two big buttons say plainly who you'll play with: Play online,
 * where the server finds people and bots fill in, and Play with friends, whose step holds the match types as cards
 * to pick up before opening a table. An invite link joins its table from here. The table gives way when
 * a short phone or the keyboard leaves too little room. A phone on its side has it beside the buttons instead.
 */
@Composable
private fun StartScreen(
    controller: GameController,
    name: String,
    onName: (String) -> Unit,
    onStandings: () -> Unit,
    onHelp: () -> Unit,
    helpOpen: Boolean,
    fromStandings: Boolean,
) {
    var target by rememberSaveable { mutableStateOf(2) }
    // The Play with friends step, where the match length is picked.
    var friends by rememberSaveable { mutableStateOf(false) }
    var sawFriends by remember { mutableStateOf(false) }
    var nameError by remember { mutableStateOf(false) }
    if (friends) ClosesOnBack { friends = false }
    val nameFocus = remember { FocusRequester() }
    val focus = LocalFocusManager.current
    val invite = controller.joinTarget

    fun requireName(): Boolean {
        if (isValidPlayerName(name)) {
            nameError = false
            return true
        }
        nameError = true
        controller.say("Please enter your name to play")
        runCatching { nameFocus.requestFocus() }
        return false
    }

    // Somebody has been asked to the table above, or sits at it: the start screen is that table's screen now.
    val seated = controller.playersView.open && controller.uiModel.phase != GamePhase.IDLE
    // The shelf of players, up from a tap on Invite list until it is closed.
    var inviting by rememberSaveable { mutableStateOf(false) }
    val canInvite = invite == null && !friends && (!seated || controller.uiModel.members.size < 4)
    val shelf = inviting && canInvite
    if (seated && !shelf && controller.uiModel.members.size < 2) ClosesOnBack { controller.leaveTable() }
    val news = inviteNews(controller)

    // [width]: how wide the buttons may be.
    @Composable
    fun controls(compact: Boolean, width: Dp) {
        // The torn edges and tilts reach past each button's box, so they need a clear gap to look apart.
        val gap = if (compact) 14.dp else 22.dp
        // The table says who is who, so a small screen leaves the name out.
        if (seated) { if (!compact) Box(Modifier.heightIn(min = 44.dp), contentAlignment = Alignment.Center) { Txt(name, size = 22) } }
        else NameField(
            name = name,
            onName = {
                if (isValidPlayerName(it)) nameError = false
                onName(it)
            },
            onDone = { focus.clearFocus() },
            width = minOf(width, NAME_WIDTH),
            error = nameError,
            focusRequester = nameFocus,
        )
        if (nameError) {
            Spacer(Modifier.size(3.dp))
            Txt("Please enter your name to play", Modifier.testTag("name-error"), size = 14, color = Red)
        }
        Spacer(Modifier.size(gap))

        if (invite != null) {
            val checking = controller.joinChecking
            BigSealButton(
                if (checking) "Finding the table…" else "Join the table",
                Modifier.testTag("invite-join").size(width, (if (compact) 50.dp else 62.dp) * LocalDensity.current.fontScale).alpha(if (checking) 0.55f else 1f),
                enabled = !checking,
                fontSize = if (compact) 21 else 24,
                detail = { TableName(invite, size = 16, least = 13, Modifier.padding(horizontal = 14.dp), color = PaperLight) },
            ) { if (requireName()) { focus.clearFocus(); controller.joinByLink(name, invite) } }
            Spacer(Modifier.size(4.dp))
            Row(horizontalArrangement = Arrangement.spacedBy(6.dp), verticalAlignment = Alignment.CenterVertically) {
                controller.joinStatus?.takeIf { !checking }?.let {
                    Txt(seatsNote(it.seated), Modifier.testTag("invite-seats").padding(horizontal = 8.dp), size = 16, italic = true, opacity = 0.8f)
                    Txt("·", Modifier.unread(), size = 16, opacity = 0.4f)
                }
                LinkButton("not this time", { controller.dismissJoin() }, Modifier.testTag("invite-dismiss"))
            }
            Spacer(Modifier.size(if (compact) 4.dp else 6.dp))
        }
        // The link's table can't be joined: why, in the button's place, above the usual ways to play.
        controller.tableNote?.let { note ->
            Txt(
                note,
                Modifier.testTag("invite-unavailable").padding(horizontal = 24.dp).widthIn(max = 340.dp),
                size = if (compact) 16 else 18,
                italic = true,
            )
            Spacer(Modifier.size(gap))
        }

        // Joining is what somebody with an invite came for, so the other ways to play are quieter then.
        val quiet = invite != null
        val buttonHeight = if (compact) (if (quiet) 42.dp else 50.dp) else (if (quiet) 52.dp else 62.dp)
        val buttonFont = if (compact) (if (quiet) 21 else 25) else (if (quiet) 24 else 28)
        val buttonModifier = Modifier.size(width, buttonHeight)
        val titleGap = if (compact) 6.dp else 10.dp
        val cardHeight = if (compact && quiet) 50.dp else if (compact || quiet) 62.dp else 84.dp
        val cardGap = if (!compact) 16.dp else if (quiet) 10.dp else 14.dp
        val linkGap = if (compact) 4.dp else 12.dp
        // The friends step is the taller one. Both take its room, so nothing above them moves from one to the other.
        val scale = LocalDensity.current.fontScale
        val title = (if (compact) 25.dp else 29.dp) * scale
        val steps = maxOf(
            title + titleGap + cardHeight + cardGap + buttonHeight + linkGap + LINK_HEIGHT,
            buttonHeight * 2 + 22.dp + linkGap + LINK_HEIGHT + if (invite == null && !shelf) INVITE_LIST_HEIGHT * scale + linkGap + TORN_EDGE else 0.dp,
        )
        // With an invitation above it in a small window, the shorter step starts at the top, which keeps its links on screen.
        val place = if (compact && quiet) Arrangement.Top else Arrangement.Center
        @Composable
        fun inviteList() {
            if (!canInvite || shelf) return
            Spacer(Modifier.size(TORN_EDGE))
            InviteListButton(controller) { focus.clearFocus(); inviting = true }
            Spacer(Modifier.size(linkGap))
        }
        Column(Modifier.heightIn(min = steps), verticalArrangement = place, horizontalAlignment = Alignment.CenterHorizontally) {
            if (seated) {
                val model = controller.uiModel
                BigSealButton(
                    when (model.members.size) { 4 -> "Start game"; 2, 3 -> "Start with bots"; else -> "Play with bots" },
                    Modifier.testTag("players-start").then(buttonModifier),
                    enabled = model.phase == GamePhase.LOBBY,
                    fontSize = buttonFont,
                ) { controller.startWithBots() }
                Spacer(Modifier.size(22.dp))
                if (model.members.size < 4) BigSealButton("Share invite link", Modifier.testTag("players-share").then(buttonModifier), fontSize = buttonFont, look = InkSeal, tilt = 1.1f) { controller.shareTable() }
                else Spacer(Modifier.size(buttonHeight))
                Spacer(Modifier.size(linkGap))
                inviteList()
                LinkButton("Leave table", { inviting = false; controller.leaveTable() }, Modifier.testTag("players-leave"), size = 18)
            } else if (friends) {
                // Play with friends: how long the match runs, then a table to invite them to.
                Txt("Play with friends", Modifier.testTag("friends-title").readFirst(), size = if (compact) 21 else 24, weight = FontWeight.W500)
                Spacer(Modifier.size(titleGap))
                Row(horizontalArrangement = Arrangement.spacedBy(12.dp), verticalAlignment = Alignment.CenterVertically) {
                    // A narrow column leaves no margin for the unpicked card's tilt.
                    val cardWidth = if (width < 272.dp) 124.dp else 132.dp
                    TargetChoice("Quick", "+2 wins · −2 busts", target == 2, -2f, cardWidth, cardHeight, Modifier.testTag("target-quick")) { target = 2 }
                    TargetChoice("Classic", "+6 wins · −6 busts", target == 6, 2f, cardWidth, cardHeight, Modifier.testTag("target-classic")) { target = 6 }
                }
                Spacer(Modifier.size(cardGap))
                BigSealButton("Open a table", Modifier.testTag("create-button").then(buttonModifier), fontSize = buttonFont, look = if (quiet) QuietSeal else RedSeal) {
                    if (requireName()) {
                        focus.clearFocus()
                        controller.createTable(name, target)
                    }
                }
                Spacer(Modifier.size(linkGap))
                LinkButton("back", { focus.clearFocus(); friends = false; sawFriends = true }, Modifier.testTag("friends-back"), size = 18)
            } else {
                // Online is the headline: the server finds people, and bots fill the seats it can't.
                BigSealButton("Play online", Modifier.testTag("play-online").then(buttonModifier), fontSize = buttonFont, look = if (quiet) QuietSeal else RedSeal) {
                    if (requireName()) {
                        focus.clearFocus()
                        controller.playOnline(name)
                    }
                }
                Spacer(Modifier.size(22.dp))
                BigSealButton(
                    "Play with friends",
                    Modifier.testTag("friends-button").then(if (sawFriends) Modifier.readFirst() else Modifier).then(buttonModifier),
                    fontSize = buttonFont,
                    look = if (quiet) QuietSeal else InkSeal,
                    tilt = 1.1f,
                ) {
                    if (requireName()) {
                        focus.clearFocus()
                        friends = true
                    }
                }
                Spacer(Modifier.size(linkGap))
                inviteList()
                Row(
                    horizontalArrangement = Arrangement.spacedBy(6.dp),
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    LinkButton("Standings", { focus.clearFocus(); onStandings() }, Modifier.testTag("standings-button").then(if (fromStandings && !sawFriends) Modifier.readFirst() else Modifier), size = 18)
                    Txt("·", Modifier.unread(), size = 16, opacity = 0.4f)
                    LinkButton("How to play", { focus.clearFocus(); onHelp() }, Modifier.testTag("help-button").readAfter(helpOpen), size = 18)
                }
            }
        }
        // The shelf says these itself while it is up.
        if (!shelf) StatusNote(news.ifEmpty { if (seated && canSwap(controller)) "Tap an opponent to swap partners" else "" })
        // goHome leaves the last status behind: an abandoned connection attempt says nothing true here.
        StatusNote(controller.statusText.takeUnless { it == "Connecting…" || it == "Rejoining your match…" || it.startsWith("Your table is ready") }.orEmpty())
    }

    PaperScreen("28") {
        WithInviteShelf(controller, shelf, onClose = { inviting = false }, onInvite = {
            if (requireName()) {
                focus.clearFocus()
                controller.invite(it, name)
            }
        }) { window -> BoxWithConstraints(Modifier.fillMaxSize()) {
            val (maxWidth, height) = sizeNow()
            // Two columns only on a phone that's really on its side. A keyboard also makes a portrait phone wider
            // than it is tall, and two columns there are too narrow for the buttons.
            if (window.width > window.height && window.height < SIDEWAYS_HEIGHT && window.width >= SIDEWAYS_WIDTH) {
                Row(Modifier.fillMaxSize(), verticalAlignment = Alignment.CenterVertically) {
                    // The keyboard leaves room only for the name.
                    val beside = height >= 210.dp
                    if (beside) {
                        HomePicture(controller, name, titleSize = 44, needed = seated, Modifier.weight(1f).fillMaxHeight().padding(vertical = 4.dp)) {
                            UpdateNote(controller, compact = true)
                        }
                    }
                    Column(
                        Modifier.weight(1f).fillMaxHeight().verticalScroll(rememberScrollState()).padding(vertical = 8.dp),
                        horizontalAlignment = Alignment.CenterHorizontally,
                        verticalArrangement = Arrangement.Center,
                    ) { controls(compact = true, width = minOf((if (beside) maxWidth / 2 else maxWidth) - 32.dp, BUTTON_WIDTH)) }
                }
            } else {
                // A split screen is short. A phone with its keyboard up only looks it, and its buttons keep their size.
                val keyboard = with(LocalDensity.current) { WindowInsets.ime.getBottom(this).toDp() }
                val compact = height + keyboard < 600.dp
                val inset = if (maxWidth < 340.dp) 20.dp else 44.dp
                HomePicture(
                    controller,
                    name,
                    titleSize = if (height < 700.dp) 56 else 76,
                    needed = seated,
                    Modifier.fillMaxWidth().verticalScroll(rememberScrollState()).heightIn(min = height).padding(vertical = if (compact) 8.dp else 14.dp),
                ) {
                    controls(compact, width = minOf(maxWidth - inset * 2, BUTTON_WIDTH))
                    UpdateNote(controller, compact)
                }
            }
        } }
    }
}

/**
 * The game's title and the table's picture above [rest], all in the middle. The picture is as
 * large as the room [rest] leaves. Where that is too little for both, the title goes first, and the picture below half its
 * size. With somebody asked to the table ([needed]) it always shows, and the screen scrolls.
 */
@Composable
private fun HomePicture(controller: GameController, name: String, titleSize: Int, needed: Boolean, modifier: Modifier, rest: @Composable ColumnScope.() -> Unit) {
    Layout(
        listOf(
            { Txt("28", size = titleSize, weight = FontWeight.W500, spacing = 6f) },
            { HomeTable(controller, name) },
            { Column(horizontalAlignment = Alignment.CenterHorizontally, content = rest) },
        ),
        modifier,
    ) { (title, picture, below), constraints ->
        val free = constraints.copy(minWidth = 0, minHeight = 0)
        val shown = mutableListOf(below.single().measure(free))
        val gap = 10.dp.roundToPx()
        var room = constraints.minHeight - shown[0].height - gap
        val heading = title.single().measure(free)
        val least = (HOME_TABLE_HEIGHT * if (needed) 0.8f else 0.5f).roundToPx()
        val both = room - heading.height >= least
        if (both) room -= heading.height
        if (needed || room >= least) shown.add(0, picture.single().measure(free.copy(maxHeight = maxOf(room, (HOME_TABLE_HEIGHT * 0.7f).roundToPx().takeIf { needed } ?: 0))))
        if (both || (shown.size == 1 && heading.height <= room)) shown.add(0, heading)
        val used = shown.sumOf { it.height } + if (shown.size > 1) gap else 0
        val height = maxOf(used, constraints.minHeight)
        layout(constraints.maxWidth, height) {
            var y = (height - used) / 2
            shown.forEachIndexed { i, it ->
                if (i > 0 && i == shown.lastIndex) y += gap
                it.place((constraints.maxWidth - it.width) / 2, y)
                y += it.height
            }
        }
    }
}

/** How a big seal is painted: its paper, the edge under it and its words. */
internal class Seal(val fill: Color, val edge: Color, val words: Color = PaperLight)
internal val RedSeal = Seal(Red, Color(0xFF7C2C21))
internal val InkSeal = Seal(Ink, Color(0xFF241C18))
internal val QuietSeal = Seal(Color(0xFFE9DDCC), Color(0xFFB9A893), Ink)

/** The loudest button in the game: a red seal that presses into the paper. [detail] goes under its words. */
@Composable
internal fun BigSealButton(
    text: String,
    modifier: Modifier = Modifier,
    enabled: Boolean = true,
    fontSize: Int = 32,
    look: Seal = RedSeal,
    tilt: Float = -1.2f,
    detail: @Composable () -> Unit = {},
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
                if (!pressed) translate(top = 4.dp.toPx()) { drawPath(outline, look.edge) }
                drawPath(outline, look.fill)
            }
            .clickable(source, indication = null, enabled = enabled, role = Role.Button, onClick = onClick),
        contentAlignment = Alignment.Center,
    ) {
        Column(horizontalAlignment = Alignment.CenterHorizontally) {
            Txt(text, size = fontSize, weight = FontWeight.W600, color = look.words, spacing = 0f, maxLines = 1)
            detail()
        }
    }
}

/** Text on a brushed line rather than in a form box. A first-time player sees "Enter your name". */
@Composable
private fun NameField(
    name: String,
    onName: (String) -> Unit,
    onDone: () -> Unit,
    width: Dp,
    error: Boolean,
    focusRequester: FocusRequester,
) {
    val style = TextStyle(
        fontFamily = Cormorant,
        // A long name shrinks to stay whole, with room left beside it for the cursor.
        fontSize = sizeToFit(name, width - 20.dp, size = 23, least = 14, spacing = 0f).sp,
        color = Ink,
        textAlign = TextAlign.Center,
    )
    val source = remember { MutableInteractionSource() }
    val focused by source.collectIsFocusedAsState()
    CompositionLocalProvider(LocalTextSelectionColors provides TextSelectionColors(Ink, Ink.copy(alpha = 0.2f))) {
      BasicTextField(
        value = name,
        onValueChange = onName,
        modifier = Modifier.testTag("name-input").semantics { contentDescription = "Your name" }.focusRequester(focusRequester).width(width),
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
                    .heightIn(min = 44.dp * LocalDensity.current.fontScale) // the same for smaller letters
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
            Txt(caption, size = sizeToFit(caption, width - 10.dp, size = 15, least = 11), opacity = 0.65f)
        }
    }
}

// --- seats ---

/**
 * Four seats, ours at the near side: round an oval, or side by side in a window too wide or too short for one ([row]).
 * The rings of players across from each other are level, whatever is under them. [rowHeight] keeps the room a taller
 * seat will need.
 */
@Composable
private fun Seats(row: Boolean, width: Dp, ringHeight: Dp, rowHeight: Dp = SEAT_HEIGHT, seat: @Composable (view: Int, modifier: Modifier) -> Unit) {
    if (row) {
        val gap = if (width < 500.dp) 6.dp else 14.dp
        val each = Modifier.width(minOf((width - 16.dp - gap * 3) / 4, SEAT_WIDTH))
        Row(Modifier.heightIn(min = rowHeight), horizontalArrangement = Arrangement.spacedBy(gap)) {
            listOf(3, 2, 1, 0).forEach { seat(it, each) }
        }
    } else {
        Box(
            Modifier.size(width = minOf(width - 16.dp, 360.dp), height = ringHeight).drawBehind {
                drawOval(
                    Ink.copy(alpha = 0.18f),
                    topLeft = Offset(48.dp.toPx(), 40.dp.toPx()),
                    size = Size(size.width - 96.dp.toPx(), size.height - 80.dp.toPx()),
                    style = Stroke(1.4.dp.toPx(), pathEffect = PathEffect.dashPathEffect(floatArrayOf(7f, 9f))),
                )
            },
        ) {
            val level = Modifier.padding(top = (ringHeight - SEAT_HEIGHT) / 2)
            seat(2, Modifier.align(Alignment.TopCenter).width(SEAT_WIDTH))
            seat(3, level.align(Alignment.TopStart).width(SEAT_WIDTH))
            seat(1, level.align(Alignment.TopEnd).width(SEAT_WIDTH))
            seat(0, Modifier.align(Alignment.BottomCenter).width(SEAT_WIDTH))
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
    val called = controller.uiModel.names[controller.selfEmail]?.let { controller.displayName(controller.selfEmail) }
    val selfNames = listOf(called ?: typedName.trim().ifEmpty { "You" }, controller.displayName(controller.selfEmail))
    // Once seated the search is gone, and the seats the server gave stand in for it.
    val seats = if (search != null) {
        // Its names are only the letters in the emails, so they come from the ids when it has those.
        val names = if (search.members.size == search.names.size) search.members.map(controller::displayName) else search.names
        searchSeats(search.found, names, selfNames, search.members, controller.selfEmail)
    } else {
        val members = controller.uiModel.members.filter { it != controller.selfEmail && !it.startsWith("bot-") }
        searchSeats(1 + members.size, members.map(controller::displayName), selfNames, members, controller.selfEmail)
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
                    playerProfile(controller.selfEmail).copy(displayName = name, avatar = initial(name))
                } else {
                    // the colour they will have at the table comes from their id
                    seat.member?.let { playerProfile(it).copy(displayName = name, avatar = initial(name)) }
                        ?: playerProfile(name)
                }
                TakenSeat(profile, if (seat.self) "you" else null, false, null, null, modifier.testTag(if (seat.self) "search-seat-self" else "search-seat-found"))
            }
        }
    }

    PaperScreen("Finding players", Modifier.testTag("search-screen")) {
        BoxWithConstraints(Modifier.fillMaxSize()) {
            val (maxWidth, maxHeight) = sizeNow()
            val fontScale = LocalDensity.current.fontScale
            val row = maxWidth > maxHeight || maxHeight < SEATS_IN_ROW
            val tight = row && maxHeight < SEATS_TIGHT * fontScale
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
                Seats(row, maxWidth, ringHeight = (maxHeight - SEARCH_REST * fontScale).coerceIn(240.dp, 360.dp)) { view, modifier -> seat(view, modifier) }
                SearchClock(found, left, inLine = tight, Modifier.padding(top = if (tight) 0.dp else 6.dp))
                Txt("Quick match · first to 2", size = if (tight) 14 else 15, opacity = 0.55f)
                Spacer(Modifier.size(if (tight) 15.dp else 18.dp))
                BigSealButton(
                    if (botsAsked && !found) "Starting…" else "Start now",
                    Modifier.testTag("search-bots-now").padding(horizontal = 44.dp).widthIn(max = BUTTON_WIDTH).fillMaxWidth()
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

/** The seconds until bots fill in, large, with what they mean underneath, or beside them where the height is short. */
@Composable
private fun SearchClock(found: Boolean, left: Int?, inLine: Boolean, modifier: Modifier = Modifier) {
    val seconds = left?.takeIf { !found && it > 0 }
    val words = when {
        found -> "dealing…"
        left == null -> "asking the server…"
        left > 0 -> "second${if (left == 1) "" else "s"} until your table is full"
        else -> "taking seats…"
    }

    // The number comes a moment after the screen and goes when the table is full, and its room stays.
    @Composable
    fun number(size: Int) {
        if (seconds != null) Txt("$seconds", Modifier.testTag("search-seconds"), size = size, weight = FontWeight.W500, color = Red, spacing = 0f)
    }
    val scale = LocalDensity.current.fontScale
    if (inLine) {
        Row(modifier.testTag("search-clock").heightIn(min = 37.dp * scale), horizontalArrangement = Arrangement.spacedBy(6.dp), verticalAlignment = Alignment.CenterVertically) {
            number(30)
            Txt(words, size = 15, opacity = 0.65f, italic = true)
        }
    } else {
        Column(modifier.testTag("search-clock").heightIn(min = 72.dp * scale), verticalArrangement = Arrangement.Center, horizontalAlignment = Alignment.CenterHorizontally) {
            number(44)
            Txt(words, size = 15, opacity = 0.65f, italic = true)
        }
    }
}

/** An empty seat that is still being looked for: a faint ring that breathes. */
@Composable
private fun WaitingSeat(modifier: Modifier) {
    val reduce = LocalReduceMotion.current
    val pulse = rememberInfiniteTransition(label = "waiting-seat")
    val glow by pulse.animateFloat(0.42f, 0.2f, infiniteRepeatable(tween(1_200), RepeatMode.Reverse), label = "glow")
    Column(modifier.testTag("search-seat-empty"), horizontalAlignment = Alignment.CenterHorizontally) {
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
    failed: Boolean,
    onWindow: (StandingsWindow) -> Unit,
    onClaimName: (String) -> Unit,
    onClose: () -> Unit,
) {
    ClosesOnBack(onClose)
    PaperScreen("Standings") {
        BoxWithConstraints(Modifier.fillMaxSize()) {
        val (_, height) = sizeNow()
        val density = LocalDensity.current
        // The keyboard can leave room for little more than the name box. Then the whole panel scrolls, to where that is.
        // Otherwise only the list does. Large type fills the panel sooner.
        val typing = height < STANDINGS_LOWEST * (if (WindowInsets.ime.getBottom(density) > 0) density.fontScale else 1f)
        Box(Modifier.fillMaxWidth().verticalScroll(rememberScrollState()).heightIn(min = height), contentAlignment = Alignment.Center) {
        Panel(Modifier.widthIn(max = 500.dp).fillMaxWidth(0.92f).then(if (typing) Modifier else Modifier.heightIn(max = minOf(height, 660.dp))), padding = 18.dp) {
            // Large text on a small phone leaves no room for the switch beside the title, and it goes under it.
            FlowRow(
                Modifier.fillMaxWidth(),
                horizontalArrangement = Arrangement.SpaceBetween,
                verticalArrangement = Arrangement.spacedBy(6.dp),
                itemVerticalAlignment = Alignment.CenterVertically,
            ) {
                Txt("Standings", Modifier.padding(end = 12.dp), size = 26, weight = FontWeight.W500, align = TextAlign.Start)
                SegmentedTabs(STANDINGS_TABS, window.ordinal, size = 15, horizontal = 11.dp) { onWindow(StandingsWindow.entries[it]) }
            }
            Spacer(Modifier.size(12.dp))
            if (data != null) {
                YourStandingCard(data.you, onClaimName)
                Spacer(Modifier.size(10.dp))
            }
            val list = rememberScrollState()
            Column(
                (if (typing) Modifier else Modifier.weight(1f, fill = false).verticalScroll(list))
                    .fillMaxWidth()
                    .alpha(if (loading && data != null) 0.55f else 1f),
            ) {
                when {
                    failed -> Column(
                        Modifier.fillMaxWidth().padding(vertical = 16.dp).testTag("standings-error"),
                        horizontalAlignment = Alignment.CenterHorizontally,
                        verticalArrangement = Arrangement.spacedBy(12.dp),
                    ) {
                        Txt("Couldn't reach the server. Check your connection, then try again.", size = 19, opacity = 0.8f)
                        PaperButton("Retry", { onWindow(window) }, Modifier.testTag("standings-retry"), fill = PressTint)
                    }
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
        if (isRealName(clean)) {
            focus.clearFocus()
            onSave(clean)
        }
    }
    Row(
        Modifier.fillMaxWidth().height(36.dp),
        horizontalArrangement = Arrangement.spacedBy(6.dp),
        verticalAlignment = Alignment.CenterVertically,
    ) {
        // The field is the whole box, so that all of it is scrolled into view above the keyboard.
        BasicTextField(
            value = draft,
            onValueChange = { draft = firstCharacters(it, NAME_LIMIT) },
            // Taller than it looks: what a finger needs, over the space above and below. Save gets that by itself.
            modifier = Modifier.weight(1f).requiredHeight(48.dp).semantics { contentDescription = placeholder },
            singleLine = true,
            textStyle = serif(16, align = TextAlign.Start),
            cursorBrush = SolidColor(Ink),
            keyboardOptions = KeyboardOptions(capitalization = KeyboardCapitalization.Words, imeAction = ImeAction.Done),
            keyboardActions = KeyboardActions(onDone = { submit() }),
            decorationBox = { field ->
                Box(
                    Modifier
                        .padding(vertical = 6.dp)
                        .height(36.dp)
                        .background(PaperLight, RoundedCornerShape(5.dp))
                        .border(1.dp, Ink.copy(alpha = 0.3f), RoundedCornerShape(5.dp))
                        .padding(horizontal = 10.dp),
                    contentAlignment = Alignment.CenterStart,
                ) {
                    if (draft.isEmpty()) {
                        Txt(placeholder, Modifier.wordless(), size = 15, opacity = 0.48f, align = TextAlign.Start, maxLines = 1)
                    }
                    field()
                }
            },
        )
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
                .readAs(
                    "${row.rank}, ${if (row.isYou) "you, " else ""}${row.name}, ${row.points} points, " +
                        "won ${row.won} of ${row.played} matches, ${row.handsWon} hands",
                )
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
    val initial = initial(name).ifEmpty { "•" }
    Box(
        Modifier
            .size(size)
            .background(if (isYou) Red.copy(alpha = 0.06f) else PaperLight, CircleShape)
            .border(1.5.dp, accent, CircleShape),
        contentAlignment = Alignment.Center,
    ) {
        Initial(initial, size, size = if (size >= 34.dp) 18 else 15, color = accent)
    }
}

private fun standingsAccentColor(name: String): Color {
    var hash = 0
    for (ch in name.lowercase()) hash = hash * 31 + ch.code
    val hue = ((hash and 0x7FFFFFFF) % 360).toFloat()
    return Color.hsl(hue, 0.28f, 0.40f)
}

private fun formatStandingsMeta(played: Int, won: Int, handsWon: Int): String {
    val handsLabel = if (handsWon == 1) "1\u00A0hand" else "$handsWon\u00A0hands"
    if (played <= 0) {
        return if (handsWon > 0) "$handsLabel won" else "No matches yet"
    }
    val lost = maxOf(0, played - won)
    val pct = (won * 100 + played / 2) / played
    return if (handsWon > 0) "$won" + "W – ${lost}L · $pct% · $handsLabel"
    else "$won" + "W – ${lost}L · $pct%"
}

@Composable
internal fun Hairline() {
    Box(Modifier.fillMaxWidth().size(width = 0.dp, height = 1.dp).background(Ink.copy(alpha = 0.12f)))
}

// --- connecting ---

@Composable
private fun ConnectingScreen(controller: GameController) {
    PaperScreen("Connecting") {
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
    val invited = TableSeats(controller).asked
    // A tap shows at once, and asks only once, however slow the answer is.
    var asked by remember { mutableStateOf(emptySet<Int>()) }
    LaunchedEffect(model.members.size) { asked = emptySet() }

    @Composable
    fun seat(view: Int, modifier: Modifier) {
        val member = around[view]
        if (member == null) {
            val number = (me + view) % 4
            OpenSeat(model.isHost, !full, number in asked, invited[view]?.name, modifier) {
                if (number !in asked) {
                    asked = asked + number
                    controller.addBot(number)
                }
            }
        } else {
            val away = member in model.lobbyAway
            val role = when (member) {
                controller.selfEmail -> "you"
                host -> "host"
                else -> null
            }
            TakenSeat(
                playerProfile(member, model.members, model.names),
                listOfNotNull(if (away) "away" else null, role).joinToString(" · ").ifEmpty { null },
                away,
                if (model.isHost && member != controller.selfEmail) ({ controller.kick(member) }) else null,
                if (model.isHost && model.lobbySeats != null && (view == 1 || view == 3)) ({ controller.makePartner(member) }) else null,
                modifier,
            )
        }
    }

    val people = model.isHost && !full
    var inviting by rememberSaveable { mutableStateOf(false) }
    val shelf = inviting && people
    val news = inviteNews(controller)

    PaperScreen("Your table") {
        WithInviteShelf(controller, shelf, onClose = { inviting = false }, onInvite = { controller.invite(it) }) { BoxWithConstraints(Modifier.fillMaxSize()) {
            val (maxWidth, maxHeight) = sizeNow()
            val fontScale = LocalDensity.current.fontScale
            val row = maxWidth > maxHeight || maxHeight < SEATS_IN_ROW
            // A phone on its side has to fit it all, down to the links, without scrolling.
            val tight = row && maxHeight < SEATS_TIGHT * fontScale
            // Centred when it fits, as on a tall phone, and scrolling when it doesn't.
            Column(
                Modifier.verticalScroll(rememberScrollState()).fillMaxWidth().heightIn(min = maxHeight).padding(vertical = if (tight) 4.dp else 10.dp),
                verticalArrangement = Arrangement.Center,
                horizontalAlignment = Alignment.CenterHorizontally,
            ) {
                TableName(model.roomName.orEmpty(), size = if (tight) 22 else 26, least = 20, Modifier.padding(horizontal = 20.dp), weight = FontWeight.W500)
                Txt("$kind, ±${model.matchTarget}", size = if (tight) 15 else 17, opacity = 0.65f)
                Spacer(Modifier.size(if (tight) 2.dp else 8.dp))
                Seats(
                    row, maxWidth,
                    ringHeight = (maxHeight - (if (people && !shelf) LOBBY_REST + INVITE_LIST_HEIGHT + 10.dp else LOBBY_REST) * fontScale).coerceIn(300.dp, 400.dp),
                    rowHeight = if (model.isHost) SEAT_HEIGHT + KICK_HEIGHT else SEAT_HEIGHT,
                ) { view, modifier -> seat(view, modifier) }
                if (people && !shelf && !row) {
                    Spacer(Modifier.size(10.dp))
                    InviteListButton(controller) { inviting = true }
                }
                // Clear of the button's torn, tilted edge. The words take the button's room, so the table stays where it is
                // when the last seat fills.
                Spacer(Modifier.size(if (tight) 14.dp else 18.dp))
                Box(Modifier.height(if (tight) 46.dp else 62.dp), contentAlignment = Alignment.Center) {
                    if (!model.isHost) {
                        Txt("Waiting for the host to start", size = 21, opacity = 0.6f)
                    } else if (full) {
                        BigSealButton("Start the hand", Modifier.testTag("start-game").padding(horizontal = 44.dp).widthIn(max = BUTTON_WIDTH).fillMaxSize(), fontSize = if (tight) 24 else 28) {
                            controller.startGame()
                        }
                    } else {
                        Txt("Waiting for ${4 - model.members.size} more", Modifier.testTag("start-game"), size = 21, opacity = 0.6f)
                    }
                }
                Spacer(Modifier.size(if (tight) 0.dp else 6.dp))
                FlowRow(horizontalArrangement = Arrangement.spacedBy(12.dp, Alignment.CenterHorizontally)) {
                    if (people && !shelf && row) InviteListButton(controller) { inviting = true }
                    LinkButton("Share invite link", { model.roomName?.let(shareInvite) }, Modifier.testTag("invite-button"), size = 18)
                    LinkButton(if (model.isHost) "Close table" else "Leave table", { controller.leaveTable() }, Modifier.testTag("leave-table"), size = 18)
                }
                // The hint above already says what the host does next.
                val waitsForAway = if (model.isHost && full && model.lobbyAway.isNotEmpty()) "The game can start once everyone is back." else ""
                Box(Modifier.heightIn(min = 21.dp * fontScale)) {
                    StatusNote(controller.statusText.takeUnless { it.startsWith("Your table is ready") }.orEmpty().ifEmpty { if (shelf) "" else news }.ifEmpty { waitsForAway })
                }
            }
        } }
    }
}

@Composable
private fun OpenSeat(canFill: Boolean, open: Boolean, waiting: Boolean, invited: String?, modifier: Modifier, onFill: () -> Unit) {
    if (invited != null) return Column(modifier.readAs("$invited, asked…"), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.size(72.dp), contentAlignment = Alignment.Center) {
            BrushedEnso(true)
            Initial(initial(invited), 72.dp, size = 26, color = Red)
        }
        NameTxt(invited, size = 17, least = 12)
        Txt("asked…", size = 14, color = Red, maxLines = 1)
    }
    val body = if (canFill && open) modifier.testTag("add-bot").clickable(role = Role.Button, onClick = onFill) else modifier
    val words = if (waiting) "Seating a bot" else if (canFill && open) "Empty seat, add a bot" else "Empty seat"
    Column(body.readAs(words), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.size(72.dp), contentAlignment = Alignment.Center) {
            BrushedEnso(false, Modifier.alpha(0.42f))
            Txt(if (waiting) "…" else "+", size = 30, opacity = 0.6f, spacing = 0f)
        }
        Txt(if (waiting) "Seating…" else "Empty", size = 17, opacity = 0.7f, maxLines = 1)
        if (canFill && !waiting) Txt("add a bot", size = 14, opacity = 0.6f, maxLines = 1)
    }
}

@Composable
private fun TakenSeat(profile: PlayerProfile, tag: String?, away: Boolean, onKick: (() -> Unit)?, onPartner: (() -> Unit)?, modifier: Modifier) {
    val reduce = LocalReduceMotion.current
    val arrive = remember { Animatable(if (reduce) 1f else 0.2f) }
    LaunchedEffect(Unit) {
        if (!reduce) {
            arrive.animateTo(1.14f, tween(230))
            arrive.animateTo(1f, tween(130))
        }
    }
    Column(modifier, horizontalAlignment = Alignment.CenterHorizontally) {
        val words = listOfNotNull(profile.displayName, tag?.replace(" · ", ", ")).joinToString(", ")
        Column(Modifier.fillMaxWidth().readAs(words), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(
            Modifier.size(72.dp).graphicsLayer {
                scaleX = arrive.value
                scaleY = arrive.value
                alpha = if (away) 0.45f else 1f
            },
            contentAlignment = Alignment.Center,
        ) {
            BrushedEnso(false)
            if (profile.isBot) {
                BasicText(profile.avatar, style = TextStyle(fontSize = 28.sp, color = Color.Black))
            } else {
                Initial(profile.avatar, 72.dp, size = 26, color = accentColor(profile.accent))
            }
        }
        NameTxt(profile.displayName, size = 17, least = 12)
        if (tag != null) Txt(tag, size = 14, opacity = 0.6f, maxLines = 1)
        }
        // One line where a seat is wide, as on a phone's side, and two where it isn't.
        if (onKick != null) FlowRow(horizontalArrangement = Arrangement.Center, itemVerticalAlignment = Alignment.CenterVertically) {
            Box(Modifier.size(KICK_HEIGHT).testTag("kick").semantics { contentDescription = "Remove ${profile.displayName}" }.clickable(role = Role.Button, onClick = onKick), contentAlignment = Alignment.Center) {
                Box(Modifier.size(22.dp).border(1.dp, Red.copy(alpha = 0.4f), CircleShape), contentAlignment = Alignment.Center) {
                    BasicText("✕", Modifier.wordless(), style = TextStyle(color = Red, fontSize = 12.sp))
                }
            }
            if (onPartner != null) PartnerButton(profile.displayName, onPartner)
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
    val toLobby = controller.returningTo == SessionPlace.LOBBY
    val pulse = rememberInfiniteTransition(label = "reconnect")
    val titleAlpha by pulse.animateFloat(1f, 0.45f, infiniteRepeatable(tween(1_100), RepeatMode.Reverse), label = "title")
    PaperScreen("Connection lost", Modifier.testTag("reconnecting-screen")) {
        Panel(Modifier.widthIn(max = 490.dp).fillMaxWidth(0.86f).verticalScroll(rememberScrollState())) {
            Txt("Connection lost", Modifier.alpha(titleAlpha), size = 22, weight = FontWeight.W500)
            Spacer(Modifier.size(10.dp))
            Txt(
                if (toLobby) "Your seat is kept for a few minutes — getting you back to the table…"
                else "Your match is still running — getting you back to the table…",
                size = 19,
                opacity = 0.85f,
            )
            Spacer(Modifier.size(14.dp))
            PaperButton(
                if (toLobby) "Leave the table" else "Abandon the match",
                { controller.stopReturning() },
                Modifier.testTag("reconnecting-abandon"),
                color = Red,
            )
        }
    }
}

/** Only the player may take the seat back: two devices reconnecting by themselves would fight over it for ever. */
@Composable
private fun PlayingElsewhereScreen(controller: GameController) {
    PaperScreen("Playing on another device", Modifier.testTag("elsewhere-screen")) {
        Panel(Modifier.widthIn(max = 490.dp).fillMaxWidth(0.86f).verticalScroll(rememberScrollState())) {
            Txt("Playing on another device", size = 22, weight = FontWeight.W500)
            Spacer(Modifier.size(10.dp))
            Txt("Your game is open on another device. You can carry on there, or here.", size = 19, opacity = 0.85f)
            Spacer(Modifier.size(14.dp))
            PaperButton("Play here", { controller.playHere() }, Modifier.testTag("play-here"))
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
        // In a small window the title and the button say enough.
        if (!compact || offer == UpdateOffer.DOWNLOADING) {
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
        }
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
    PaperScreen("Time to update", Modifier.testTag("update-screen")) {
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
        PaperScreen("Can't run the table", Modifier.testTag("unsupported-screen")) {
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
