package dev.synth.app.ui

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.LinearEasing
import androidx.compose.animation.core.tween
import androidx.compose.foundation.Image
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.interaction.collectIsPressedAsState
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.ColumnScope
import androidx.compose.foundation.layout.FlowRow
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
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
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.remember
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.draw.drawWithContent
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Rect
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ColorFilter
import androidx.compose.ui.graphics.Path
import androidx.compose.ui.graphics.drawscope.clipPath
import androidx.compose.ui.graphics.drawscope.translate
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.res.painterResource
import androidx.compose.ui.semantics.LiveRegionMode
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.heading
import androidx.compose.ui.semantics.liveRegion
import androidx.compose.ui.semantics.paneTitle
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.GameController
import dev.synth.app.InviteNotices
import dev.synth.app.R
import dev.synth.core.Asked
import dev.synth.core.GamePhase
import dev.synth.core.InviteCard
import dev.synth.core.PLAYERS_REFRESH_MS
import dev.synth.core.PlayerEntry
import dev.synth.core.agoWords
import dev.synth.core.busyWords
import dev.synth.core.initial
import dev.synth.core.isWaitingTable
import dev.synth.core.playerProfile
import kotlinx.coroutines.delay

// Who is here, and inviting them, as app/src/ui/PlayersScreen.ts draws it on the web: our own table with the others
// under it, and the card an invite arrives on. core/Players.kt decides what shows.

private val CARD_WIDTH = 108.dp
private val CARD_HEIGHT = 158.dp
private val SUITS = listOf("♠", "♥", "♣", "♦")
// The seats in the order the server fills them, from ours: left, across, right.
private val GUEST_VIEWS = listOf(3, 2, 1)

private fun accentOf(id: String): Color = listOf(Red, Indigo, Green, Ink)[Math.floorMod(id.hashCode(), 4)]

/** The start screen's way in: how many others are here. */
@Composable
internal fun PlayersButton(online: Int?, compact: Boolean, modifier: Modifier, onClick: () -> Unit) {
    val some = (online ?: 0) > 0
    Pressable(
        onClick,
        modifier.testTag("players-button"),
        shape = RoundedCornerShape(9.dp),
        fill = PaperLight,
        border = Ink.copy(alpha = 0.6f),
        contentAlignment = Alignment.CenterStart,
    ) {
        Row(Modifier.fillMaxWidth().padding(horizontal = 14.dp, vertical = 4.dp), verticalAlignment = Alignment.CenterVertically) {
            Column(Modifier.weight(1f)) {
                Row(verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(8.dp)) {
                    if (some) Box(Modifier.size(9.dp).background(Green, CircleShape))
                    Txt(
                        if (!some) "See who plays" else if (online == 1) "1 player online" else "$online players online",
                        size = if (compact) 18 else 20,
                        weight = FontWeight.W600,
                        maxLines = 1,
                    )
                }
                if (!compact) Txt(
                    if (some) "Invite someone to your table" else "Invite them, now or for later",
                    size = 15, italic = true, opacity = 0.75f, maxLines = 1,
                )
            }
            Txt("›", Modifier.unread(), size = 26, opacity = 0.7f)
        }
    }
}

/** Said once, on the start screen: others can see you, and here is how not to be seen. */
@Composable
internal fun PlayersNote(controller: GameController, width: Dp) {
    Column(Modifier.testTag("players-note").width(width).padding(top = 6.dp), horizontalAlignment = Alignment.CenterHorizontally) {
        Txt("Other players can see your name and when you were last here.", size = 15, opacity = 0.75f)
        Row(horizontalArrangement = Arrangement.spacedBy(10.dp)) {
            LinkButton("Hide me", { controller.tellPlayers(hide = true) }, Modifier.testTag("players-note-hide"))
            LinkButton("OK", { controller.tellPlayers(hide = false) }, Modifier.testTag("players-note-ok"))
        }
    }
}

@Composable
internal fun PlayersScreen(controller: GameController) {
    val players = controller.players
    ClosesOnBack { players.goBack() }
    LaunchedEffect(Unit) {
        while (true) {
            delay(PLAYERS_REFRESH_MS)
            players.refresh()
        }
    }
    PaperScreen("Players", Modifier.testTag("players-screen")) {
        BoxWithConstraints(Modifier.fillMaxSize()) {
            val (maxWidth, maxHeight) = sizeNow()
            val sideways = maxWidth > maxHeight && maxHeight < 620.dp
            Column(Modifier.fillMaxSize()) {
                Box(Modifier.fillMaxWidth().padding(horizontal = 12.dp, vertical = 4.dp)) {
                    Pressable(
                        { players.goBack() },
                        Modifier.testTag("players-back").size(44.dp).semantics { contentDescription = "Back" },
                        shape = CircleShape,
                        fill = PaperLight.copy(alpha = 0.72f),
                        border = Ink.copy(alpha = 0.3f),
                    ) { Txt("‹", Modifier.wordless(), size = 26) }
                    Txt("Players", Modifier.align(Alignment.Center).semantics { heading() }.readFirst(), size = 26, weight = FontWeight.W600)
                }
                if (sideways) {
                    Row(Modifier.weight(1f)) {
                        Column(Modifier.weight(1f).fillMaxHeight(), horizontalAlignment = Alignment.CenterHorizontally) {
                            Column(Modifier.weight(1f).verticalScroll(rememberScrollState())) { OurTable(controller, minOf(maxWidth / 2 - 24.dp, 360.dp)) }
                            TableButtons(controller, short = true)
                        }
                        Column(Modifier.weight(1f).verticalScroll(rememberScrollState()).padding(start = 8.dp, end = 20.dp, bottom = 16.dp)) { People(controller) }
                    }
                } else {
                    Column(Modifier.weight(1f).verticalScroll(rememberScrollState()), horizontalAlignment = Alignment.CenterHorizontally) {
                        OurTable(controller, minOf(maxWidth - 16.dp, 380.dp))
                        Column(Modifier.widthIn(max = 620.dp).fillMaxWidth().padding(start = 20.dp, end = 20.dp, bottom = 16.dp)) { People(controller) }
                    }
                    TableButtons(controller, short = maxHeight < 560.dp)
                }
            }
        }
    }
}

/** Four seats: ours, whoever has come, and whoever is asked while their answer is awaited. */
@Composable
private fun OurTable(controller: GameController, width: Dp) {
    val model = controller.uiModel
    val view = controller.playersView
    val waiting = isWaitingTable(model)
    val seats = if (waiting) model.lobbySeats ?: listOf(controller.selfEmail, null, null, null) else listOf(controller.selfEmail, null, null, null)
    val me = seats.indexOf(controller.selfEmail).coerceAtLeast(0)
    val around = List(4) { seats[(me + it) % 4] }
    val asked = GUEST_VIEWS.filter { around[it] == null }.zip(view.asked).toMap()

    @Composable
    fun seat(seat: Int, modifier: Modifier) {
        val member = around[seat]
        val invited = asked[seat]
        Column(modifier.width(112.dp), horizontalAlignment = Alignment.CenterHorizontally) {
            when {
                seat == 0 -> SeatWords("You", null) { Ring(controller.playerName, Ink, 60.dp) }
                member != null -> {
                    val profile = playerProfile(member, model.members, model.names)
                    SeatWords(profile.displayName, if (member in model.lobbyAway) "away" else "at your table") {
                        if (profile.isBot) Ring("", Ink, 60.dp) { BasicText(profile.avatar, style = TextStyle(fontSize = 24.sp)) }
                        else Ring(profile.displayName, accentColor(profile.accent), 60.dp)
                        Box(
                            Modifier.align(Alignment.BottomEnd).graphicsLayer { rotationZ = -6f }.background(Green, RoundedCornerShape(4.dp)).padding(horizontal = 5.dp),
                        ) { Txt("In", size = 13, weight = FontWeight.W600, color = PaperLight) }
                    }
                }
                invited != null -> SeatWords(invited.name, "asked…", Red) { RunDownRing(invited, 60.dp) }
                else -> Column(Modifier.readAs("Empty seat"), horizontalAlignment = Alignment.CenterHorizontally) {
                    Box(Modifier.size(60.dp)) { BrushedEnso(false, Modifier.alpha(0.35f)) }
                    Txt("empty seat", size = 15, italic = true, opacity = 0.7f, maxLines = 1)
                }
            }
        }
    }

    val height = 262.dp * LocalDensity.current.fontScale.coerceAtLeast(1f)
    Box(Modifier.size(width, height)) {
        seat(2, Modifier.align(Alignment.TopCenter))
        seat(3, Modifier.align(Alignment.CenterStart))
        seat(1, Modifier.align(Alignment.CenterEnd))
        Txt("Your table", Modifier.align(Alignment.Center), size = 20, weight = FontWeight.W600)
        seat(0, Modifier.align(Alignment.BottomCenter))
    }
}

@Composable
private fun SeatWords(name: String, under: String?, color: Color = Ink, ring: @Composable androidx.compose.foundation.layout.BoxScope.() -> Unit) {
    Column(Modifier.fillMaxWidth().readAs(listOfNotNull(name, under).joinToString(", ")), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.size(60.dp), contentAlignment = Alignment.Center, content = ring)
        NameTxt(name, size = 17, least = 12)
        if (under != null) Txt(under, size = 14, italic = true, color = color, opacity = 0.8f, maxLines = 1)
    }
}

/** A brushed ring with an initial in it. */
@Composable
private fun Ring(name: String, color: Color, size: Dp, modifier: Modifier = Modifier, content: (@Composable () -> Unit)? = null) {
    Box(modifier.size(size), contentAlignment = Alignment.Center) {
        BrushedEnso(false)
        if (content != null) content() else Initial(initial(name).ifEmpty { "?" }, size, size = (size.value * 0.4f).toInt(), color = color)
    }
}

/** The ring in red, running out clockwise until the answer is due. */
@Composable
private fun RunDownRing(asked: Asked, size: Dp) {
    val left = remember(asked) { Animatable(1f) }
    LaunchedEffect(asked) {
        val now = System.currentTimeMillis()
        val rest = (asked.until - now).coerceAtLeast(0)
        left.snapTo((rest.toFloat() / (asked.until - asked.from)).coerceIn(0f, 1f))
        left.animateTo(0f, tween(rest.toInt(), easing = LinearEasing))
    }
    Box(Modifier.size(size), contentAlignment = Alignment.Center) {
        val art = painterResource(R.drawable.enso)
        Image(art, contentDescription = null, Modifier.fillMaxSize().alpha(0.2f))
        Image(
            art,
            contentDescription = null,
            Modifier.fillMaxSize().drawWithContent {
                val sector = Path().apply {
                    moveTo(center.x, center.y)
                    arcTo(Rect(Offset.Zero, this@drawWithContent.size).inflate(this@drawWithContent.size.width), -90f, -359.9f * left.value, false)
                    close()
                }
                clipPath(sector) { this@drawWithContent.drawContent() }
            },
            colorFilter = ColorFilter.tint(Red),
        )
        Initial(initial(asked.name), size, size = (size.value * 0.4f).toInt(), color = Red)
    }
}

@Composable
private fun ColumnScope.People(controller: GameController) {
    val view = controller.playersView
    val players = controller.players
    // The connection's own trouble shows here too, since this screen covers where it is usually said.
    val connecting = controller.uiModel.phase == GamePhase.CONNECTING
    val said = view.status.ifEmpty { controller.statusText.takeIf { it.isNotEmpty() && controller.uiModel.phase == GamePhase.IDLE }.orEmpty() }
    if (said.isNotEmpty() || connecting) {
        Txt(said.ifEmpty { "Opening your table…" }, Modifier.testTag("players-status").semantics { liveRegion = LiveRegionMode.Polite }.padding(vertical = 4.dp), size = 17, color = Red, align = TextAlign.Start)
    }
    val here = view.players.size - view.recent.size
    Row(Modifier.padding(top = 4.dp, bottom = 6.dp), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(10.dp)) {
        Txt("Online now", Modifier.semantics { heading() }, size = 22, weight = FontWeight.W600)
        if (here > 0) Txt("$here here", size = 16, italic = true, opacity = 0.75f)
    }
    if (here == 0) {
        Txt(
            if (view.loaded) "Nobody else is online just now. Leave an invite below, or bring a friend." else "Looking around…",
            Modifier.testTag("players-nobody"), size = 17, italic = true, opacity = 0.75f, align = TextAlign.Start,
        )
    }
    FlowRow(horizontalArrangement = Arrangement.spacedBy(10.dp), verticalArrangement = Arrangement.spacedBy(10.dp)) {
        view.here.forEachIndexed { index, player -> PlayerCard(player, index) { players.invite(player) } }
    }
    if (view.recent.isNotEmpty()) {
        Txt("Here recently", Modifier.padding(top = 16.dp, bottom = 4.dp).semantics { heading() }, size = 22, weight = FontWeight.W600)
        Hairline()
        view.recent.forEach { RecentRow(it) { players.leaveInvite(it.id) } }
    }
    Spacer(Modifier.size(12.dp))
    LinkButton(
        if (view.you?.listed ?: true) "Other players can see me: on" else "Other players can see me: off",
        { controller.toggleListed() },
        Modifier.testTag("players-listed"),
    )
    if (controller.inviteNotices != InviteNotices.UNAVAILABLE) LinkButton(
        if (controller.inviteNotices == InviteNotices.ON) "Notify me of invites: on" else "Notify me of invites: off",
        { controller.toggleInviteNotices() },
        Modifier.testTag("invite-notices"),
    )
}

@Composable
private fun PlayerCard(player: PlayerEntry, index: Int, onInvite: () -> Unit) {
    val busy = busyWords(player.status)
    val source = remember(player.id) { MutableInteractionSource() }
    val pressed by source.collectIsPressedAsState()
    val scale = LocalDensity.current.fontScale.coerceAtLeast(1f)
    Box(
        Modifier
            .testTag("player-card")
            .size(CARD_WIDTH, CARD_HEIGHT * scale)
            .graphicsLayer {
                rotationZ = if (index % 2 == 0) -1f else 1f
                translationY = if (pressed) 2.dp.toPx() else 0f
            }
            .paperCard(player.id.hashCode())
            .clickable(source, indication = null, enabled = busy == null, role = Role.Button, onClick = onInvite)
            .readAs(if (busy != null) "${player.name}. $busy" else "Invite ${player.name}"),
    ) {
        Txt(SUITS[index % 4] + "\uFE0E", Modifier.padding(start = 8.dp, top = 4.dp), size = 16, color = if (index % 2 == 0) Ink else Red)
        Column(
            Modifier.fillMaxSize().alpha(if (busy == null) 1f else 0.6f).padding(top = 18.dp, start = 4.dp, end = 4.dp, bottom = 10.dp),
            horizontalAlignment = Alignment.CenterHorizontally,
        ) {
            Ring(player.name, accentOf(player.id), 50.dp)
            Box(Modifier.fillMaxWidth(), contentAlignment = Alignment.Center) { NameTxt(player.name, size = 18, least = 12) }
            Spacer(Modifier.weight(1f))
            if (busy != null) Txt(busy, size = 15, italic = true, maxLines = 1)
            else SmallSeal("Invite")
        }
    }
}

@Composable
private fun SmallSeal(text: String) {
    Box(
        Modifier.size(76.dp, 32.dp * LocalDensity.current.fontScale.coerceAtLeast(1f)).drawBehind {
            val outline = sealOutline(size, text.hashCode(), 6.dp.toPx(), 1.dp.toPx())
            translate(top = 3.dp.toPx()) { drawPath(outline, RedSeal.edge) }
            drawPath(outline, RedSeal.fill)
        },
        contentAlignment = Alignment.Center,
    ) { Txt(text, size = 17, weight = FontWeight.W600, color = PaperLight, spacing = 0f, maxLines = 1) }
}

/** Torn paper with a soft edge under it. */
private fun Modifier.paperCard(seed: Int): Modifier = drawBehind {
    val outline = sealOutline(size, seed, 6.dp.toPx(), 1.dp.toPx())
    translate(top = 3.dp.toPx()) { drawPath(outline, Ink.copy(alpha = 0.16f)) }
    drawPath(outline, PaperLight)
    drawPath(outline, Ink.copy(alpha = 0.5f), style = androidx.compose.ui.graphics.drawscope.Stroke(1.dp.toPx()))
}

@Composable
private fun RecentRow(player: PlayerEntry, onLeave: () -> Unit) {
    Row(Modifier.testTag("player-row").fillMaxWidth().heightIn(min = 58.dp), verticalAlignment = Alignment.CenterVertically) {
        Ring(player.name, accentOf(player.id), 40.dp, Modifier.alpha(0.6f).unread())
        Column(Modifier.weight(1f).padding(horizontal = 12.dp)) {
            NameTxt(player.name, size = 18, least = 13)
            Txt(agoWords(player.ago) + if (player.together) " · Played together" else "", size = 15, italic = true, opacity = 0.75f, maxLines = 1)
        }
        if (player.invited) Txt("Invite left", size = 16, italic = true, color = Green, maxLines = 1)
        else LinkButton("Leave invite", onLeave, Modifier.testTag("leave-invite").semantics { contentDescription = "Leave an invite for ${player.name}" })
    }
}

/** Starting with whoever came, and bringing a friend who isn't on the list. */
@Composable
private fun TableButtons(controller: GameController, short: Boolean) {
    val model = controller.uiModel
    val seated = if (isWaitingTable(model)) model.members.size else 0
    val height = if (short) 44.dp else 54.dp
    val button = Modifier.padding(horizontal = 24.dp).widthIn(max = 346.dp).fillMaxWidth().height(height * LocalDensity.current.fontScale.coerceAtLeast(1f))
    Column(Modifier.fillMaxWidth().padding(top = 8.dp, bottom = 14.dp), horizontalAlignment = Alignment.CenterHorizontally) {
        if (seated > 1 && model.isHost) {
            BigSealButton(if (seated >= 4) "Start game" else "Start now, bots fill the rest", Modifier.testTag("players-start").then(button), fontSize = if (short) 19 else 21, tilt = -0.6f) {
                controller.startWithBots()
            }
            Spacer(Modifier.size(12.dp))
        }
        if (seated < 4) {
            BigSealButton(
                "Share an invite link",
                Modifier.testTag("players-share").then(button),
                fontSize = if (short) 19 else 21,
                look = if (seated > 1) QuietSeal else InkSeal,
                tilt = 0.4f,
            ) { controller.players.share() }
        }
    }
}

/** An invite, as a card dealt to us. It lies over whatever menu is on screen. */
@Composable
internal fun InviteCardOverlay(controller: GameController, card: InviteCard) {
    val players = controller.players
    ClosesOnBack { players.answer(false) }
    val live = card as? InviteCard.Live
    val first = live?.invite?.name ?: (card as InviteCard.Left).invites[0].name
    val several = card is InviteCard.Left && card.invites.size > 1
    Box(
        Modifier
            .testTag("invite-card")
            .semantics { paneTitle = card.title }
            .fillMaxSize()
            .background(PaperMid.copy(alpha = 0.86f))
            .takesTouches()
            .windowInsetsPadding(MenuInsets),
        contentAlignment = Alignment.Center,
    ) {
        BoxWithConstraints {
            val short = sizeNow().height < 440.dp
            Box(Modifier.verticalScroll(rememberScrollState()).padding(horizontal = 24.dp, vertical = 10.dp)) {
                Column(
                    Modifier.entrance().widthIn(max = 336.dp).fillMaxWidth().graphicsLayer { rotationZ = -0.6f }.paperCard(first.hashCode())
                        .padding(horizontal = 24.dp, vertical = if (short) 8.dp else 20.dp),
                    horizontalAlignment = Alignment.CenterHorizontally,
                ) {
                    val ring = if (short) 68.dp else 96.dp
                    Box(Modifier.unread()) {
                        if (live != null) RunDownRing(Asked(live.invite.id, first, live.from, live.until), ring) else Ring(first, Red, ring)
                    }
                    Spacer(Modifier.size(if (short) 2.dp else 10.dp))
                    Txt(card.title, Modifier.testTag("invite-title").readFirst(), size = if (short) 24 else 27, weight = FontWeight.W600)
                    Txt(card.detail, size = 18, opacity = 0.8f)
                    Spacer(Modifier.size(if (short) 10.dp else 18.dp))
                    BigSealButton(
                        if (live != null) "Sit down" else if (several) "See who's here" else "Invite them back",
                        Modifier.testTag("invite-main").fillMaxWidth().height((if (short) 48.dp else 58.dp) * LocalDensity.current.fontScale.coerceAtLeast(1f)),
                        fontSize = 24,
                    ) { players.answer(true) }
                    Spacer(Modifier.size(if (short) 6.dp else 12.dp))
                    LinkButton(if (live != null) "Not now" else "Close", { players.answer(false) }, Modifier.testTag("invite-other"), size = 18)
                    if (!several) LinkButton("Stop invites from $first", { players.block() }, Modifier.testTag("invite-block"), size = 15)
                }
            }
        }
    }
}
