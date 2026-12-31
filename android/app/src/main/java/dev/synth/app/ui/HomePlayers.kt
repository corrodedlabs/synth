package dev.synth.app.ui

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.tween
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.horizontalScroll
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.ColumnScope
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.RowScope
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.absoluteOffset
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.ime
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
import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.setValue
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.StrokeCap
import androidx.compose.ui.graphics.TransformOrigin
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.layout.layout
import androidx.compose.ui.platform.LocalDensity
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
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.GameController
import dev.synth.core.InviteCard
import dev.synth.core.PLAYERS_REFRESH_MS
import dev.synth.core.PlayerEntry
import dev.synth.core.PlayerStatus
import dev.synth.core.agoWords
import dev.synth.core.busyWords
import dev.synth.core.initial
import dev.synth.core.isWaitingTable
import dev.synth.core.playerProfile
import kotlin.math.abs
import kotlinx.coroutines.delay

// Who is here: "Invite list" slides a shelf of them up under our table, and a tap asks one to a seat at it.
// core/Players.kt decides what shows.

internal val HOME_TABLE_WIDTH = 320.dp
internal val HOME_TABLE_HEIGHT = 200.dp
private val ButtonShape = RoundedCornerShape(9.dp)
private const val MOST_SHOWN = 20

private val ROLES = listOf("you", "opponent", "partner", "opponent")

private val Plum = Color(0xFF7A3B63)
private val GreenEdge = Color(0xFF1F4425)
private val OnlineGreen = Color(0xFF37A24A)
private val BusyAmber = Color(0xFFD9902F)
private val AwayGrey = Color(0xFF9A8E84)
private val ShelfWood = Color(0xFF3A2720)
private val ShelfEdge = Color(0xFF5B4033)
private val ShelfInk = Color(0xFFFBF1E2)
private val Tile = Color(0xFFFBF3E4)
private val TileOff = Color(0xFFE4D8C5)
private val SMALL_SHELF = 600.dp // a window shorter than this gets the low shelf
private const val NEWS_MS = 8_000L
internal val INVITE_LIST_HEIGHT = 44.dp

/** The same for a name wherever it shows. Ours is red, so nobody else's is. */
private fun accentOf(name: String): Color = listOf(Indigo, Plum, Green, PassBrown)[Math.floorMod(name.hashCode(), 4)]

/** A person: their initial on a disc of their colour. */
@Composable
private fun Medallion(name: String, size: Dp, color: Color, modifier: Modifier = Modifier) {
    Box(modifier.size(size).background(color, CircleShape), contentAlignment = Alignment.Center) {
        Initial(initial(name).ifEmpty { "?" }, size, size = (size.value * 0.5f).toInt(), color = PaperLight)
    }
}

/** Who has which seat, going round from ours. */
internal class TableSeats(controller: GameController) {
    private val model = controller.uiModel
    private val alone = listOf(controller.selfEmail, null, null, null)
    private val seats = if (isWaitingTable(model)) model.lobbySeats ?: alone else alone
    private val me = seats.indexOf(controller.selfEmail).coerceAtLeast(0)
    val members: List<String?> = List(4) { seats[(me + it) % 4] }
}

/**
 * Four seats around a small fan of real cards. Yours has your initial in it. The others stay empty until
 * somebody sits down, and a tap on one of them brings up what the host can do: [onPerson].
 */
@Composable
internal fun HomeTable(controller: GameController, name: String, chosen: String?, onPerson: (String) -> Unit) {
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
            val profile = member?.takeIf { view != 0 }?.let { playerProfile(it, model.members, model.names) }
            val called = profile?.displayName
            val role = if (member in model.lobbyAway) "away" else ROLES[view]
            val canTap = profile != null && canManage(controller)
            val ring = @Composable {
                Box(Modifier.size(52.dp), contentAlignment = Alignment.Center) {
                    when {
                        view == 0 -> Medallion(name, 46.dp, Red)
                        called != null -> key(called) {
                            Arriving {
                                if (profile?.isBot == true) {
                                    BrushedEnso(false)
                                    BasicText(profile.avatar, style = TextStyle(fontSize = 22.sp))
                                } else Medallion(called, 46.dp, accentOf(called))
                                if (member == chosen) Box(Modifier.size(52.dp).border(2.5.dp, Ink, CircleShape))
                            }
                        }
                        else -> BrushedEnso(false, Modifier.alpha(0.45f))
                    }
                }
            }
            val words = @Composable { align: TextAlign ->
                if (called != null) {
                    Txt(called, size = sizeToFit(called, if (view == 2) 90.dp else 86.dp, 16, least = 11, weight = FontWeight.W600, spacing = 0f), weight = FontWeight.W600, spacing = 0f, align = align, maxLines = 1)
                    Txt(role, size = 13, opacity = 0.8f, spacing = 0f, align = align, maxLines = 1)
                }
            }
            val said = when {
                view == 0 -> null
                called != null -> "$called, $role"
                else -> "Empty seat"
            }
            val touch = Modifier
                .then(if (canTap) Modifier.testTag("seat-person").clickable(remember { MutableInteractionSource() }, indication = null, onClickLabel = "Choose what to do", role = Role.Button) { onPerson(member!!) } else Modifier)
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

/** What became of the last invite, for a while, or else whom we wait for. */
@Composable
internal fun inviteNews(controller: GameController): String {
    val news = controller.playersView.status
    LaunchedEffect(news) {
        if (news.isNotEmpty()) {
            delay(NEWS_MS)
            controller.players.forgetNews()
        }
    }
    val asked = controller.playersView.asked
    return news.ifEmpty { if (asked.isEmpty()) "" else "Invite sent to ${asked.joinToString(" and ") { it.name }}" }
}

/** We are the host of a waiting table, and may say who sits where. */
internal fun canManage(controller: GameController): Boolean = controller.uiModel.isHost && isWaitingTable(controller.uiModel)

/** Tells the host that the people at the table can be tapped. */
internal fun seatHint(controller: GameController): String =
    if (canManage(controller) && controller.uiModel.members.size > 1) "Tap a player to swap or remove them" else ""

/** Opens the shelf. The dot says somebody is there to call. */
@Composable
internal fun InviteListButton(controller: GameController, onClick: () -> Unit) {
    // Whoever sits at our table is online too, but isn't in the list.
    val online = controller.playersView.players.any { it.status == PlayerStatus.AVAILABLE }
    Pressable(
        onClick,
        Modifier.testTag("invite-list").heightIn(min = INVITE_LIST_HEIGHT)
            .semantics { contentDescription = if (online) "Invite list, players online" else "Invite list" },
        shape = CircleShape, fill = PaperLight, border = Ink.copy(alpha = 0.35f),
    ) {
        Row(Modifier.padding(horizontal = 20.dp).wordless(), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(9.dp)) {
            if (online) Box(Modifier.size(10.dp).background(OnlineGreen, CircleShape))
            Txt("Invite list", size = 19, weight = FontWeight.W600, spacing = 0f, maxLines = 1)
        }
    }
}

/**
 * A menu with the shelf of players under it while [open]. The shelf takes its room from [content] and never lies over
 * it. It makes way for the keyboard. While somebody at the table or in the list is [chosen], theirs is there instead. [content] gets the size of the whole window.
 */
@Composable
internal fun WithInviteShelf(controller: GameController, open: Boolean, onClose: () -> Unit, onInvite: (PlayerEntry) -> Unit, chosen: String?, onChosen: (String?) -> Unit, content: @Composable (DpSize) -> Unit) {
    BoxWithConstraints(Modifier.fillMaxSize()) {
        val window = sizeNow()
        val keyboard = WindowInsets.ime.getBottom(LocalDensity.current) > 0
        Column(Modifier.fillMaxSize()) {
            Box(Modifier.weight(1f).fillMaxWidth()) { content(window) }
            val low = window.height < SMALL_SHELF
            // Whoever was tapped may have left since.
            val member = chosen?.takeIf { it in controller.uiModel.members && canManage(controller) }
            val listed = controller.playersView.players.firstOrNull { open && it.id == chosen }
            if (member != null) key(member) { MemberShelf(controller, member, low) { onChosen(null) } }
            else if (listed != null) key(listed.id) { ListedShelf(controller, listed, low, { onChosen(null) }) { onInvite(listed); onChosen(null) } }
            else if (open && !keyboard) InviteShelf(controller, low, onClose, onInvite, onChosen)
        }
    }
}

@Composable
private fun InviteShelf(controller: GameController, low: Boolean, onClose: () -> Unit, onInvite: (PlayerEntry) -> Unit, onPerson: (String) -> Unit) {
    ClosesOnBack(onClose)
    val view = controller.playersView
    LaunchedEffect(Unit) {
        while (true) {
            controller.players.refresh()
            delay(PLAYERS_REFRESH_MS)
        }
    }
    val asked = view.asked.map { it.id }.toSet()
    val people = view.inOrder.take(MOST_SHOWN)
    val hint = when {
        view.status.isNotEmpty() -> view.status
        seatHint(controller).isNotEmpty() -> seatHint(controller)
        people.any { it.status != PlayerStatus.AWAY } -> "Tap Invite to call them"
        people.isNotEmpty() -> "No one is online. Leave an invite"
        !view.loaded -> "Looking for players…"
        else -> "No one is online right now"
    }
    Shelf("invite-shelf", "Invite list", low) {
        Row(Modifier.fillMaxWidth().padding(start = 14.dp, end = 4.dp), verticalAlignment = Alignment.CenterVertically) {
            Txt(
                hint,
                Modifier.weight(1f).testTag("players-status").semantics { liveRegion = LiveRegionMode.Polite },
                size = 17, weight = FontWeight.W600, color = ShelfInk, spacing = 0f, align = TextAlign.Start, maxLines = 2,
            )
            ShelfLink("Close", "invite-close", onClose)
        }
        if (people.isEmpty()) Box(Modifier.fillMaxWidth().heightIn(min = if (low) 62.dp else 120.dp).padding(horizontal = 24.dp), contentAlignment = Alignment.Center) {
            if (view.loaded) Txt("Send a friend an invite link instead.", size = 17, color = ShelfInk, opacity = 0.85f, spacing = 0f)
        } else Row(
            Modifier.testTag("people").horizontalScroll(rememberScrollState()).padding(horizontal = 12.dp),
            horizontalArrangement = Arrangement.spacedBy(9.dp),
        ) { people.forEach { person -> key(person.id) { Person(person, low, person.id in asked, { onPerson(person.id) }) { onInvite(person) } } } }
    }
}

/** Somebody at our table, and what the host can do about them. */
@Composable
private fun MemberShelf(controller: GameController, member: String, low: Boolean, onClose: () -> Unit) {
    val model = controller.uiModel
    val profile = playerProfile(member, model.members, model.names)
    val view = TableSeats(controller).members.indexOf(member)
    val doing = when {
        member in model.lobbyAway -> "Away for now"
        view == 2 -> "Your partner"
        view > 0 -> "Your opponent"
        else -> "At your table"
    }
    PersonShelf(profile.displayName, doing, profile.avatar.takeIf { profile.isBot }, low, onClose, onBlock = if (profile.isBot) null else ({ controller.block(member) })) { each, height ->
        if ((view == 1 || view == 3) && model.lobbySeats != null) {
            PlainButton("Make partner", each.testTag("make-partner"), height, 19, fill = Green) { controller.makePartner(member); onClose() }
            Spacer(Modifier.size(10.dp))
        }
        PlainButton("Remove", each.testTag("remove-person"), height, 19, fill = Tile, words = Red) { controller.kick(member); onClose() }
    }
}

/** Somebody in the invite list. */
@Composable
private fun ListedShelf(controller: GameController, player: PlayerEntry, low: Boolean, onClose: () -> Unit, onInvite: () -> Unit) {
    val invited = isInvited(player, controller.playersView.asked.any { it.id == player.id })
    PersonShelf(player.name, doing(player) + if (invited) ", invite sent" else "", null, low, onClose, onBlock = { controller.block(player.id) }) { each, height ->
        if (!invited && busyWords(player.status) == null) PlainButton("Invite", each.testTag("invite-person"), height, 19, fill = Green, onClick = onInvite)
    }
}

/** One person, with [buttons] of the given size and height, and Block, which asks once more. */
@Composable
private fun PersonShelf(
    name: String, doing: String, emoji: String?, low: Boolean, onClose: () -> Unit, onBlock: (() -> Unit)?,
    buttons: @Composable RowScope.(each: Modifier, height: Dp) -> Unit,
) {
    var sure by remember { mutableStateOf(false) }
    ClosesOnBack { if (sure) sure = false else onClose() }
    Shelf("person-shelf", name, low) {
        Row(Modifier.fillMaxWidth().padding(start = 16.dp, end = 4.dp, top = if (low) 2.dp else 8.dp), verticalAlignment = Alignment.CenterVertically) {
            val size = if (low) 40.dp else 50.dp
            if (emoji != null) Box(Modifier.size(size).background(Tile, CircleShape), contentAlignment = Alignment.Center) {
                BasicText(emoji, Modifier.wordless(), style = TextStyle(fontSize = (size.value * 0.5f).sp))
            } else Medallion(name, size, accentOf(name), Modifier.wordless())
            Column(Modifier.weight(1f).padding(start = 12.dp, end = if (sure) 12.dp else 0.dp)) {
                Txt(if (sure) "Block $name?" else name, size = 20, weight = FontWeight.W600, color = ShelfInk, spacing = 0f, align = TextAlign.Start, maxLines = 1)
                Txt(if (sure) "You won't see or be able to invite each other again." else doing, size = 16, color = ShelfInk, opacity = 0.85f, spacing = 0f, align = TextAlign.Start, maxLines = 2)
            }
            if (!sure) {
                if (onBlock != null) ShelfLink("Block", "block-person") { sure = true }
                ShelfLink("Close", "person-close", onClose)
            }
        }
        Spacer(Modifier.size(if (low) 6.dp else 14.dp))
        Row(Modifier.fillMaxWidth().padding(horizontal = 14.dp), horizontalArrangement = Arrangement.Center) {
            val each = Modifier.weight(1f, fill = false).widthIn(max = 260.dp).fillMaxWidth()
            val height = if (low) 44.dp else 50.dp
            if (sure) {
                PlainButton("Cancel", each.testTag("block-cancel"), height, 19, fill = Tile, words = Ink) { sure = false }
                Spacer(Modifier.size(10.dp))
                PlainButton("Block", each.testTag("block-sure"), height, 19) { onBlock?.invoke(); onClose() }
            } else buttons(each, height)
        }
        Spacer(Modifier.size(if (low) 2.dp else 8.dp))
    }
}

/** The dark board that slides up under a menu. */
@Composable
private fun Shelf(tag: String, title: String, low: Boolean, content: @Composable ColumnScope.() -> Unit) {
    val reduce = LocalReduceMotion.current
    val down = remember { Animatable(if (reduce) 0f else 1f) }
    LaunchedEffect(Unit) { down.animateTo(0f, tween(280)) }
    Column(
        Modifier.testTag(tag).semantics { paneTitle = title }.fillMaxWidth()
            .graphicsLayer { translationY = down.value * size.height }
            .drawBehind {
                // Out past a camera cutout's margin, to the edges of the screen.
                val far = 200.dp.toPx()
                drawRect(ShelfWood, Offset(-far, 0f), Size(size.width + far * 2, size.height + far))
                drawRect(ShelfEdge, Offset(-far, 0f), Size(size.width + far * 2, 6.dp.toPx()))
            }
            .padding(top = 6.dp, bottom = if (low) 8.dp else 14.dp),
        content = content,
    )
}

@Composable
private fun ShelfLink(text: String, tag: String, onClick: () -> Unit) {
    Box(
        Modifier.testTag(tag).heightIn(min = 44.dp).clickable(role = Role.Button, onClick = onClick).padding(horizontal = 12.dp),
        contentAlignment = Alignment.Center,
    ) {
        Txt(text, Modifier.drawBehind {
            drawLine(ShelfInk.copy(alpha = 0.6f), Offset(0f, size.height), Offset(size.width, size.height), 1.dp.toPx())
        }, size = 17, weight = FontWeight.W600, color = ShelfInk, spacing = 0f)
    }
}

/** Drawn, as the game's typeface has none. */
@Composable
private fun Tick() = Canvas(Modifier.size(14.dp)) {
    val line = 2.4.dp.toPx()
    val turn = Offset(size.width * 0.38f, size.height * 0.82f)
    drawLine(Green, Offset(size.width * 0.06f, size.height * 0.52f), turn, line, StrokeCap.Round)
    drawLine(Green, turn, Offset(size.width * 0.94f, size.height * 0.18f), line, StrokeCap.Round)
}

private fun doing(player: PlayerEntry): String =
    if (player.status == PlayerStatus.AWAY) "Seen ${agoWords(player.ago)}" else busyWords(player.status) ?: "Online"

/** An invite of ours is on their screen, or waits for them to come back. */
private fun isInvited(player: PlayerEntry, asked: Boolean) = asked || (player.status == PlayerStatus.AWAY && player.invited)

/** A tap on the person tells more ([onPerson]), and one on the button invites them. */
@Composable
private fun Person(player: PlayerEntry, low: Boolean, asked: Boolean, onPerson: () -> Unit, onInvite: () -> Unit) {
    val away = player.status == PlayerStatus.AWAY
    val busy = busyWords(player.status)
    val under = doing(player)
    val invited = isInvited(player, asked)
    val free = busy == null && !invited
    val tile = Modifier.background(Tile, RoundedCornerShape(12.dp))
    val about = Modifier.testTag("person").clickable(remember { MutableInteractionSource() }, indication = null, onClickLabel = "Choose what to do", role = Role.Button, onClick = onPerson)
        .readAs("${player.name}, $under${if (invited) ", invite sent" else ""}")

    @Composable
    fun face(size: Dp) = Box(Modifier.size(size), contentAlignment = Alignment.Center) {
        Medallion(player.name, size, accentOf(player.name), Modifier.alpha(if (away) 0.55f else 1f))
        // Green for free, amber for busy, grey for away.
        val dot = if (away) AwayGrey else if (busy != null) BusyAmber else OnlineGreen
        Box(Modifier.align(Alignment.BottomEnd).size(14.dp).background(Tile, CircleShape).padding(2.dp).background(dot, CircleShape))
    }

    @Composable
    fun words(room: Dp, align: TextAlign) {
        // As tall as the tallest name, so the buttons of all the tiles are level.
        Box(Modifier.height(with(LocalDensity.current) { 24.sp.toDp() }), contentAlignment = Alignment.Center) {
            Txt(player.name, size = sizeToFit(player.name, room, 17, least = 11, weight = FontWeight.W600, spacing = 0f), weight = FontWeight.W600, spacing = 0f, align = align, maxLines = 1)
        }
        Txt(under, size = sizeToFit(under, room, 14, least = 10, spacing = 0f), weight = FontWeight.W500, spacing = 0f, align = align, maxLines = 1)
    }

    @Composable
    fun button(modifier: Modifier, height: Dp) = Box(
        modifier.heightIn(min = height)
            .then(if (free) Modifier.clickable(role = Role.Button, onClick = onInvite).readAs("Invite ${player.name}, $under") else Modifier.unread())
            .then(if (invited) Modifier.border(1.5.dp, Green, RoundedCornerShape(7.dp)) else Modifier)
            .then(if (free) Modifier.background(GreenEdge, RoundedCornerShape(7.dp)).padding(bottom = 3.dp) else Modifier)
            .background(if (free) Green else if (invited) Color.Transparent else TileOff, RoundedCornerShape(7.dp)),
        contentAlignment = Alignment.Center,
    ) {
        if (invited) Row(Modifier.padding(horizontal = 8.dp, vertical = 2.dp), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(6.dp)) {
            Tick()
            Txt("Sent", size = 17, weight = FontWeight.W600, color = Green, spacing = 0f, maxLines = 1)
        } else Txt(if (free) "Invite" else "Busy", Modifier.padding(horizontal = 10.dp, vertical = 2.dp), size = 17, weight = FontWeight.W600, color = if (free) PaperLight else Ink, opacity = if (free) 1f else 0.75f, spacing = 0f, maxLines = 1)
    }

    if (low) Row(tile.padding(8.dp), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(8.dp)) {
        Row(about, verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(8.dp)) {
            face(42.dp)
            Column(Modifier.width(92.dp)) { words(92.dp, TextAlign.Start) }
        }
        button(Modifier.widthIn(min = 72.dp), 40.dp)
    } else Column(tile.width(114.dp).padding(start = 7.dp, end = 7.dp, top = 9.dp, bottom = 8.dp), horizontalAlignment = Alignment.CenterHorizontally) {
        Column(about.fillMaxWidth(), horizontalAlignment = Alignment.CenterHorizontally) {
            face(50.dp)
            Spacer(Modifier.size(3.dp))
            words(100.dp, TextAlign.Center)
        }
        Spacer(Modifier.size(6.dp))
        button(Modifier.fillMaxWidth(), 40.dp)
    }
}

@Composable
private fun PlainButton(text: String, modifier: Modifier, height: Dp, size: Int, fill: Color = Red, words: Color = PaperLight, onClick: () -> Unit) {
    Pressable(onClick, modifier.heightIn(min = height), shape = ButtonShape, fill = fill, border = fill) {
        Txt(text, Modifier.padding(horizontal = 14.dp, vertical = 4.dp), size = size, weight = FontWeight.W600, color = words, spacing = 0f)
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
