package dev.synth.app.ui

import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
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
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.LiveRegionMode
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
import dev.synth.core.GamePhase
import dev.synth.core.InviteCard
import dev.synth.core.PLAYERS_REFRESH_MS
import dev.synth.core.PlayerEntry
import dev.synth.core.PlayerStatus
import dev.synth.core.agoWords
import dev.synth.core.busyWords
import dev.synth.core.initial
import dev.synth.core.isWaitingTable
import dev.synth.core.playerProfile
import kotlinx.coroutines.delay

// Who is here, and inviting them, as app/src/ui/PlayersScreen.ts draws it on the web: who plays with whom at our
// table, a list of everyone else under it, and the box an invite arrives in. core/Players.kt decides what shows.

// The seats in the order the server gives them to people: our partner's, then the others'.
private val GUEST_VIEWS = listOf(2, 3, 1)
private val ROLES = listOf("", "Opponent", "Partner", "Opponent")
private val ButtonShape = RoundedCornerShape(9.dp)

/** The same for a name wherever it shows. */
private fun accentOf(name: String): Color = listOf(Red, Indigo, Green, Ink)[Math.floorMod(name.hashCode(), 4)]

/** The start screen's way in: how many others are here. */
@Composable
internal fun PlayersButton(online: Int?, compact: Boolean, modifier: Modifier, onClick: () -> Unit) {
    val some = (online ?: 0) > 0
    Pressable(
        onClick,
        modifier.testTag("players-button"),
        shape = ButtonShape,
        fill = PaperLight,
        border = Ink.copy(alpha = 0.6f),
        contentAlignment = Alignment.CenterStart,
    ) {
        Row(
            Modifier.fillMaxWidth().padding(horizontal = 14.dp, vertical = 4.dp),
            verticalAlignment = Alignment.CenterVertically,
            horizontalArrangement = Arrangement.spacedBy(8.dp),
        ) {
            if (some) Box(Modifier.size(9.dp).background(Green, CircleShape))
            Txt(
                if (!some) "Invite players" else if (online == 1) "1 player online" else "$online players online",
                Modifier.weight(1f),
                size = if (compact) 18 else 20,
                weight = FontWeight.W600,
                align = TextAlign.Start,
                maxLines = 1,
            )
            Txt("›", Modifier.unread(), size = 26, opacity = 0.7f)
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
    PaperScreen("Invite players", Modifier.testTag("players-screen")) {
        BoxWithConstraints(Modifier.fillMaxSize()) {
            val (maxWidth, maxHeight) = sizeNow()
            val sideways = maxWidth > maxHeight && maxHeight < 620.dp
            Column(Modifier.fillMaxSize(), horizontalAlignment = Alignment.CenterHorizontally) {
                Box(Modifier.fillMaxWidth().padding(horizontal = 12.dp, vertical = 4.dp)) {
                    Pressable(
                        { players.goBack() },
                        Modifier.testTag("players-back").size(44.dp).semantics { contentDescription = "Back" },
                        shape = CircleShape,
                        fill = PaperLight.copy(alpha = 0.72f),
                        border = Ink.copy(alpha = 0.3f),
                    ) { Txt("‹", Modifier.wordless(), size = 26) }
                    Txt("Invite players", Modifier.align(Alignment.Center).semantics { heading() }.readFirst(), size = 25, weight = FontWeight.W600)
                }
                if (sideways) {
                    Row(Modifier.weight(1f)) {
                        Column(Modifier.weight(1f).fillMaxHeight().verticalScroll(rememberScrollState())) {
                            OurTable(controller)
                            TableButtons(controller)
                        }
                        Column(Modifier.weight(1f).verticalScroll(rememberScrollState()).padding(start = 8.dp, end = 20.dp, bottom = 16.dp)) { People(controller) }
                    }
                } else {
                    val width = Modifier.widthIn(max = 480.dp).fillMaxWidth()
                    Column(Modifier.weight(1f).verticalScroll(rememberScrollState()), horizontalAlignment = Alignment.CenterHorizontally) {
                        Box(width) { OurTable(controller) }
                        Column(width.padding(start = 20.dp, end = 20.dp, bottom = 16.dp)) { People(controller) }
                    }
                    Box(width) { TableButtons(controller) }
                }
            }
        }
    }
}

/** Us and our partner, against the other two: whoever has come, and whoever is asked while their answer is awaited. */
@Composable
private fun OurTable(controller: GameController) {
    val model = controller.uiModel
    val alone = listOf(controller.selfEmail, null, null, null)
    val seats = if (isWaitingTable(model)) model.lobbySeats ?: alone else alone
    val me = seats.indexOf(controller.selfEmail).coerceAtLeast(0)
    val around = List(4) { seats[(me + it) % 4] }
    val asked = GUEST_VIEWS.filter { around[it] == null }.zip(controller.playersView.asked).toMap()

    Row(Modifier.fillMaxWidth().padding(horizontal = 10.dp, vertical = 12.dp)) {
        (listOf(0) + GUEST_VIEWS).forEach { view ->
            // our side, and theirs
            if (view == 3) Box(Modifier.width(1.dp).size(1.dp, 92.dp).background(Ink.copy(alpha = 0.2f)))
            Column(Modifier.weight(1f).padding(horizontal = 2.dp), horizontalAlignment = Alignment.CenterHorizontally) {
                val member = around[view]
                val invited = asked[view]
                when {
                    view == 0 -> Seat("You", null) { Disc(controller.playerName, 54.dp, color = Ink) }
                    member != null -> {
                        val profile = playerProfile(member, model.members, model.names)
                        Seat(profile.displayName, if (member in model.lobbyAway) "Away" else ROLES[view]) {
                            if (profile.isBot) BasicText(profile.avatar, style = TextStyle(fontSize = 34.sp)) else Disc(profile.displayName, 54.dp)
                        }
                        if (view != 2 && model.isHost && model.lobbySeats != null) PartnerButton(profile.displayName) { controller.makePartner(member) }
                    }
                    invited != null -> Seat(invited.name, "Asked…") { Disc(invited.name, 54.dp, Modifier.alpha(0.45f)) }
                    else -> Seat(null, ROLES[view]) { Box(Modifier.size(54.dp).border(1.dp, Ink.copy(alpha = 0.35f), CircleShape)) }
                }
            }
        }
    }
}

/** The host's, under an opponent: they change places with whoever is the partner. */
@Composable
internal fun PartnerButton(name: String, onClick: () -> Unit) {
    Pressable(
        onClick,
        Modifier.testTag("make-partner").heightIn(min = 44.dp).semantics { contentDescription = "Make $name your partner" },
        border = Color.Transparent,
    ) { Txt("Make partner", size = 15, weight = FontWeight.W600, color = Red, spacing = 0f) }
}

@Composable
private fun Seat(name: String?, under: String?, mark: @Composable () -> Unit) {
    Column(Modifier.fillMaxWidth().readAs(listOfNotNull(name ?: "Empty seat", under).joinToString(", ")), horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.size(54.dp), contentAlignment = Alignment.Center) { mark() }
        Spacer(Modifier.size(3.dp))
        if (name != null) NameTxt(name, size = 17, least = 12)
        if (under != null) Txt(under, size = 15, opacity = 0.7f, spacing = 0f, maxLines = 1)
    }
}

/** A disc with an initial in it. */
@Composable
private fun Disc(name: String, size: Dp, modifier: Modifier = Modifier, color: Color = accentOf(name)) {
    Box(modifier.size(size).background(color, CircleShape), contentAlignment = Alignment.Center) {
        Initial(initial(name).ifEmpty { "?" }, size, size = (size.value * 0.46f).toInt(), color = PaperLight)
    }
}

@Composable
private fun People(controller: GameController) {
    val view = controller.playersView
    val players = controller.players
    // The connection's own trouble shows here too, since this screen covers where it is usually said.
    val connecting = controller.uiModel.phase == GamePhase.CONNECTING
    val said = view.status.ifEmpty { controller.statusText.takeIf { it.isNotEmpty() && controller.uiModel.phase == GamePhase.IDLE }.orEmpty() }
    if (said.isNotEmpty() || connecting) {
        Txt(
            said.ifEmpty { "Opening your table…" },
            Modifier.testTag("players-status").semantics { liveRegion = LiveRegionMode.Polite }.padding(vertical = 6.dp),
            size = 17, weight = FontWeight.W600, color = Red, align = TextAlign.Start,
        )
    }
    if (view.players.isEmpty()) {
        Txt(
            if (view.loaded) "Nobody else is online. Share a link to bring a friend." else "Looking around…",
            Modifier.testTag("players-nobody").fillMaxWidth().padding(vertical = 8.dp), size = 17, opacity = 0.75f,
        )
    }
    view.inOrder.forEach { player ->
        val asked = view.asked.any { it.id == player.id }
        Hairline()
        PersonRow(player, asked) { if (player.status == PlayerStatus.AWAY) players.leaveInvite(player.id) else players.invite(player) }
    }
}

@Composable
private fun PersonRow(player: PlayerEntry, asked: Boolean, onInvite: () -> Unit) {
    val away = player.status == PlayerStatus.AWAY
    val busy = busyWords(player.status)
    Row(Modifier.testTag("player-row").fillMaxWidth().heightIn(min = 64.dp), verticalAlignment = Alignment.CenterVertically) {
        Disc(player.name, 44.dp, Modifier.alpha(if (away) 0.45f else 1f).unread())
        Column(Modifier.weight(1f).padding(horizontal = 12.dp)) {
            NameTxt(player.name, size = 18, least = 13)
            Txt(
                if (away) (if (player.invited) "Will see it next time" else "Here ${agoWords(player.ago)}") else busy ?: "Online",
                size = 15, color = if (away || busy != null) Ink.copy(alpha = 0.7f) else Green, spacing = 0f, maxLines = 1,
            )
        }
        when {
            asked -> Txt("Asked…", Modifier.width(84.dp), size = 17, opacity = 0.7f, maxLines = 1)
            away && player.invited -> Txt("Invited", Modifier.width(84.dp), size = 17, opacity = 0.7f, maxLines = 1)
            busy == null -> PlainButton("Invite", Modifier.testTag("invite").widthIn(min = 84.dp).semantics { contentDescription = "Invite ${player.name}" }, 44.dp, 18, outlined = away, onClick = onInvite)
        }
    }
}

@Composable
private fun PlainButton(text: String, modifier: Modifier, height: Dp, size: Int, fill: Color = Red, outlined: Boolean = false, onClick: () -> Unit) {
    Pressable(onClick, modifier.heightIn(min = height), shape = ButtonShape, fill = if (outlined) Color.Transparent else fill, border = fill) {
        Txt(text, Modifier.padding(horizontal = 14.dp, vertical = 4.dp), size = size, weight = FontWeight.W600, color = if (outlined) fill else PaperLight, spacing = 0f)
    }
}

/** Starting with whoever came, and bringing a friend who isn't on the list. */
@Composable
private fun TableButtons(controller: GameController) {
    val model = controller.uiModel
    val seated = if (isWaitingTable(model)) model.members.size else 0
    Column(Modifier.fillMaxWidth().padding(start = 20.dp, end = 20.dp, top = 8.dp, bottom = 12.dp), horizontalAlignment = Alignment.CenterHorizontally) {
        if (seated > 1 && model.isHost) {
            PlainButton(if (seated >= 4) "Start game" else "Start with bots", Modifier.testTag("players-start").fillMaxWidth(), 52.dp, 21) { controller.startWithBots() }
        }
        if (seated in 2..3) {
            LinkButton("Share invite link", { controller.players.share() }, Modifier.testTag("players-share"), size = 18)
        } else if (seated < 2) {
            PlainButton("Share invite link", Modifier.testTag("players-share").fillMaxWidth(), 52.dp, 21, fill = Ink) { controller.players.share() }
        }
    }
}

/** An invite, over whatever menu is on screen. */
@Composable
internal fun InviteCardOverlay(controller: GameController, card: InviteCard) {
    val players = controller.players
    ClosesOnBack { players.answer(false) }
    val live = card is InviteCard.Live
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
        Box(Modifier.verticalScroll(rememberScrollState()).padding(horizontal = 24.dp, vertical = 10.dp)) {
            Column(
                Modifier.widthIn(max = 340.dp).fillMaxWidth().background(PaperLight, RoundedCornerShape(14.dp))
                    .border(1.dp, Ink.copy(alpha = 0.2f), RoundedCornerShape(14.dp)).padding(start = 22.dp, end = 22.dp, top = 22.dp, bottom = 8.dp),
                horizontalAlignment = Alignment.CenterHorizontally,
            ) {
                Txt(card.title, Modifier.testTag("invite-title").readFirst(), size = 26, weight = FontWeight.W600)
                Txt(card.detail, Modifier.padding(top = 4.dp, bottom = 18.dp), size = 18, opacity = 0.75f)
                PlainButton(if (live) "Join" else if (several) "See who's here" else "Invite them back", Modifier.testTag("invite-main").fillMaxWidth(), 52.dp, 22) { players.answer(true) }
                Spacer(Modifier.size(4.dp))
                LinkButton(if (live) "Not now" else "Close", { players.answer(false) }, Modifier.testTag("invite-other"), size = 18)
            }
        }
    }
}
