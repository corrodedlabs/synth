package dev.synth.app.ui

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.tween
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.horizontalScroll
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.absoluteOffset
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
import androidx.compose.runtime.key
import androidx.compose.runtime.remember
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.layout.layout
import androidx.compose.ui.graphics.TransformOrigin
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.LiveRegionMode
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.liveRegion
import androidx.compose.ui.semantics.paneTitle
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.GameController
import dev.synth.core.Asked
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
import kotlin.math.abs

// Who is here, on the start screen itself: they stand under our table, and a tap asks one of them to a seat at it.
// core/Players.kt decides what shows.

internal val HOME_TABLE_WIDTH = 320.dp
internal val HOME_TABLE_HEIGHT = 200.dp
private val ButtonShape = RoundedCornerShape(9.dp)
private const val MOST_SHOWN = 20

// The seats in the order the server gives them to people: our partner's, then the others'.
private val GUEST_VIEWS = listOf(2, 3, 1)
private val ROLES = listOf("you", "opponent", "partner", "opponent")

/** The same for a name wherever it shows. */
private fun accentOf(name: String): Color = listOf(Red, Indigo, Green, Ink)[Math.floorMod(name.hashCode(), 4)]

/** Who has which seat, going round from ours, and who is asked to the ones that are free. */
internal class TableSeats(controller: GameController) {
    private val model = controller.uiModel
    private val alone = listOf(controller.selfEmail, null, null, null)
    private val seats = if (isWaitingTable(model)) model.lobbySeats ?: alone else alone
    private val me = seats.indexOf(controller.selfEmail).coerceAtLeast(0)
    val members: List<String?> = List(4) { seats[(me + it) % 4] }
    val asked: Map<Int, Asked> = GUEST_VIEWS.filter { members[it] == null }.zip(controller.playersView.asked).toMap()
}

/**
 * Four seats around a small fan of real cards. Yours has your initial in it. The others wait for whoever you tap in the
 * row below, and a tap on an opponent makes them your partner.
 */
@Composable
internal fun HomeTable(controller: GameController, name: String) {
    val atlas = rememberCardAtlas()
    val seats = TableSeats(controller)
    val model = controller.uiModel
    Box(
        // Drawn at its own size, then made smaller where there is less room.
        Modifier.testTag("home-table").layout { measurable, constraints ->
            val drawn = measurable.measure(Constraints.fixed(HOME_TABLE_WIDTH.roundToPx(), HOME_TABLE_HEIGHT.roundToPx()))
            val scale = minOf(1f, constraints.maxWidth / drawn.width.toFloat(), constraints.maxHeight / drawn.height.toFloat())
            layout((drawn.width * scale).toInt(), (drawn.height * scale).toInt()) {
                drawn.placeWithLayer(0, 0) {
                    scaleX = scale
                    scaleY = scale
                    transformOrigin = TransformOrigin(0f, 0f)
                }
            }
        },
    ) {
        if (atlas != null) {
            // Jack of spades, ace of hearts, nine of diamonds, ten of clubs: the cards that carry the points.
            listOf(3 to 0, 0 to 2, 1 to 1, 2 to 3).forEachIndexed { i, (suit, rank) ->
                val spread = i - 1.5f
                AtlasCard(
                    atlas,
                    suit,
                    rank,
                    Modifier
                        .absoluteOffset((135 + spread * 22).dp, (60 + abs(spread) * 4).dp)
                        .size(width = 50.dp, height = 74.dp)
                        .graphicsLayer { rotationZ = spread * 9f }
                        .unread(),
                )
            }
        }

        @Composable
        fun seat(view: Int, x: Int, y: Int) {
            val member = seats.members[view]
            val asked = seats.asked[view]
            val profile = member?.takeIf { view != 0 }?.let { playerProfile(it, model.members, model.names) }
            val called = profile?.displayName ?: asked?.name
            val role = if (asked != null) "asked…" else if (member in model.lobbyAway) "away" else ROLES[view]
            val swap = profile != null && view != 2 && model.isHost && model.lobbySeats != null
            val ring = @Composable {
                Box(Modifier.size(52.dp), contentAlignment = Alignment.Center) {
                    when {
                        view == 0 -> {
                            BrushedEnso(false)
                            Initial(initial(name).ifEmpty { "?" }, 52.dp, size = 21, color = Red)
                        }
                        called != null -> key(called) {
                            Arriving {
                                // The brush goes round in red while they make up their mind, as it does for whoever's turn it is.
                                BrushedEnso(asked != null)
                                if (profile?.isBot == true) BasicText(profile.avatar, style = TextStyle(fontSize = 22.sp))
                                else Initial(initial(called), 52.dp, size = 21, color = accentOf(called))
                            }
                        }
                        else -> BrushedEnso(false, Modifier.alpha(0.45f))
                    }
                }
            }
            val words = @Composable { align: TextAlign ->
                if (called != null) {
                    Txt(called, size = sizeToFit(called, if (view == 2) 90.dp else 86.dp, 16, least = 11, weight = FontWeight.W600, spacing = 0f), weight = FontWeight.W600, spacing = 0f, align = align, maxLines = 1)
                    Txt(role, size = 13, color = if (asked != null) Red else Ink, opacity = 0.8f, spacing = 0f, align = align, maxLines = 1)
                }
            }
            val said = when {
                view == 0 -> null
                called != null -> "$called, $role"
                else -> "Empty seat"
            }
            val touch = Modifier
                .then(if (swap) Modifier.testTag("make-partner").clickable(onClickLabel = "Make them your partner", role = Role.Button) { controller.makePartner(member!!) } else Modifier)
                .then(if (said != null) Modifier.readAs(said) else Modifier.unread())
            // Beside the one across the table, and under the ones at its sides, as in a match.
            if (view == 2) Row(Modifier.absoluteOffset((x - 26).dp, (y - 26).dp).width(150.dp).then(touch), verticalAlignment = Alignment.CenterVertically) {
                ring()
                Column(Modifier.padding(start = 8.dp)) { words(TextAlign.Start) }
            } else Column(Modifier.absoluteOffset((x - 44).dp, (y - 26).dp).width(88.dp).then(touch), horizontalAlignment = Alignment.CenterHorizontally) {
                ring()
                words(TextAlign.Center)
            }
        }
        seat(2, 160, 27)
        seat(3, 44, 88)
        seat(1, 276, 88)
        seat(0, 160, 172)
    }
}

/** Somebody sitting down: they land in the seat. */
@Composable
private fun Arriving(content: @Composable () -> Unit) {
    val reduce = LocalReduceMotion.current
    val size = remember { Animatable(if (reduce) 1f else 0.2f) }
    LaunchedEffect(Unit) {
        size.animateTo(1.16f, tween(if (reduce) 0 else 220))
        size.animateTo(1f, tween(if (reduce) 0 else 130))
    }
    Box(Modifier.fillMaxSize().graphicsLayer { scaleX = size.value; scaleY = size.value }, contentAlignment = Alignment.Center) { content() }
}

/**
 * The people around: a tap asks one to our table. Those who aren't here now are fainter, and find the invite when they
 * come back. [onTap] says whether we may ask yet. Nothing shows while there is nobody at all.
 */
@Composable
internal fun PeopleRow(controller: GameController, modifier: Modifier = Modifier, onTap: (PlayerEntry) -> Unit) {
    val view = controller.playersView
    val seats = TableSeats(controller)
    val model = controller.uiModel
    LaunchedEffect(Unit) {
        while (true) {
            controller.players.refresh()
            delay(PLAYERS_REFRESH_MS)
        }
    }
    val asked = view.asked.map { it.id }.toSet()
    val people = view.inOrder.filter { it.id !in asked }.take(MOST_SHOWN)
    val opponents = model.isHost && isWaitingTable(model) && listOf(1, 3).any { seats.members[it] != null }
    val hint = when {
        view.status.isNotEmpty() -> view.status
        opponents -> "Tap an opponent to make them your partner"
        people.any { it.status != PlayerStatus.AWAY } -> "Tap a player to invite them"
        people.isNotEmpty() -> "No one is online. Tap to invite for later"
        view.loaded && asked.isEmpty() && !isWaitingTable(model) -> "No one is online right now"
        else -> ""
    }
    Column(modifier, horizontalAlignment = Alignment.CenterHorizontally) {
        Box(Modifier.heightIn(min = 22.dp), contentAlignment = Alignment.Center) {
            if (hint.isNotEmpty()) Txt(
                hint,
                Modifier.testTag("players-status").semantics { liveRegion = LiveRegionMode.Polite }.padding(horizontal = 16.dp),
                size = 15, color = if (view.status.isNotEmpty()) Red else Ink, opacity = if (view.status.isNotEmpty()) 1f else 0.75f, spacing = 0f,
            )
        }
        if (people.isNotEmpty()) Row(
            Modifier.testTag("people").horizontalScroll(rememberScrollState()).padding(horizontal = 12.dp),
            horizontalArrangement = Arrangement.spacedBy(2.dp),
        ) { people.forEach { person -> key(person.id) { Person(person) { onTap(person) } } } }
    }
}

@Composable
private fun Person(player: PlayerEntry, onTap: () -> Unit) {
    val away = player.status == PlayerStatus.AWAY
    val busy = busyWords(player.status)
    val under = if (away) (if (player.invited) "invited" else agoWords(player.ago)) else busy?.lowercase() ?: "online"
    val free = busy == null && !(away && player.invited)
    Column(
        Modifier.width(78.dp).testTag("person")
            .clickable(enabled = free, role = Role.Button, onClick = onTap)
            .readAs(if (free) "Invite ${player.name}, $under" else "${player.name}, $under")
            .padding(vertical = 2.dp),
        horizontalAlignment = Alignment.CenterHorizontally,
    ) {
        Box(Modifier.size(48.dp).alpha(if (away || busy != null) 0.5f else 1f), contentAlignment = Alignment.Center) {
            BrushedEnso(false)
            Initial(initial(player.name).ifEmpty { "?" }, 48.dp, size = 20, color = accentOf(player.name))
            if (!away && busy == null) Box(Modifier.align(Alignment.BottomEnd).padding(3.dp).size(11.dp).background(Green, CircleShape).border(1.5.dp, PaperLight, CircleShape))
        }
        Txt(player.name, size = sizeToFit(player.name, 76.dp, 15, least = 11, weight = FontWeight.W600, spacing = 0f), weight = FontWeight.W600, spacing = 0f, maxLines = 1)
        Txt(under, size = 12, color = if (!away && busy == null) Green else Ink, opacity = 0.85f, spacing = 0f, maxLines = 1)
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
private fun PlainButton(text: String, modifier: Modifier, height: Dp, size: Int, fill: Color = Red, outlined: Boolean = false, onClick: () -> Unit) {
    Pressable(onClick, modifier.heightIn(min = height), shape = ButtonShape, fill = if (outlined) Color.Transparent else fill, border = fill) {
        Txt(text, Modifier.padding(horizontal = 14.dp, vertical = 4.dp), size = size, weight = FontWeight.W600, color = if (outlined) fill else PaperLight, spacing = 0f)
    }
}

/** An invite, over whatever menu is on screen. */
@Composable
internal fun InviteCardOverlay(controller: GameController, card: InviteCard) {
    val players = controller.players
    ClosesOnBack { players.answer(false) }
    val live = card is InviteCard.Live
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
                PlainButton(if (live) "Join" else "Invite them back", Modifier.testTag("invite-main").fillMaxWidth(), 52.dp, 22) { players.answer(true) }
                Spacer(Modifier.size(4.dp))
                LinkButton(if (live) "Not now" else "Close", { players.answer(false) }, Modifier.testTag("invite-other"), size = 18)
            }
        }
    }
}
