// Who is here, and inviting them. Port of the part of app/src/ui/PlayersScreen.ts that decides what shows; the
// drawing is in the app's HomePlayers.kt. The app has no screen for it as the website does: people show on the start
// screen, and the table drawn there is the one they are asked to. The server decides who is shown, who can be asked
// and when an invite is over. The table itself is the ordinary friends' table.
package dev.synth.core

interface PlayersHost {
    /** Over the connection we have; false when there is none yet. */
    fun send(command: PlayerCommand): Boolean

    /** Connects, if we aren't. */
    fun connect()
    fun openTable()
    fun leaveTable()
    fun joinTable(roomName: String)
    fun shareTable(roomName: String)
    fun removeFromTable(member: String)

    /** The start screen is up, with nothing over it and no invite link waiting on it. */
    fun atHome(): Boolean
    fun chime()
    fun say(text: String)
}

/** An invite of ours that waits for its answer. */
data class Asked(val id: String, val name: String)

/** The card an invite arrives on: one to a table that waits now, or those left while we were away. */
sealed interface InviteCard {
    val title: String
    val detail: String

    data class Live(val invite: PlayerEvent.Invited, val from: Long) : InviteCard {
        val until: Long get() = from + invite.seconds * 1000L
        override val title get() = "${invite.name} invites you"
        override val detail get() = "${if (invite.target == 2) "Quick" else "Classic"} match · ${invite.seated} of 4 seated"
    }

    data class Left(val invites: List<WaitingInvite>) : InviteCard {
        override val title: String
            get() {
                val others = invites.size - 1
                return when (others) {
                    0 -> "${invites[0].name} wanted to play"
                    1 -> "${invites[0].name} and one other wanted to play"
                    else -> "${invites[0].name} and $others others wanted to play"
                }
            }
        override val detail
            get() = agoWords(invites[0].ago) + if (invites[0].status == PlayerStatus.AWAY) "" else " · online now"
    }
}

data class PlayersView(
    /** The start screen's own table is the one we have, or are opening, to ask somebody to. */
    val open: Boolean = false,
    /** Others who are here; null while nobody has told us. */
    val online: Int? = null,
    val players: List<PlayerEntry> = emptyList(),
    val you: PlayerSelf? = null,
    val loaded: Boolean = false,
    val asked: List<Asked> = emptyList(),
    val status: String = "",
    val card: InviteCard? = null,
) {
    /** Those who are here first. Whoever sits at our table isn't among them: the server leaves them out. */
    val inOrder: List<PlayerEntry> get() = players.sortedBy { it.status == PlayerStatus.AWAY }
}

fun agoWords(seconds: Int): String {
    val minutes = seconds / 60
    val hours = minutes / 60
    val days = hours / 24
    return when {
        minutes < 1 -> "just now"
        minutes < 60 -> "$minutes min ago"
        hours < 24 -> if (hours == 1) "1 hour ago" else "$hours hours ago"
        else -> if (days == 1) "yesterday" else "$days days ago"
    }
}

/** Why someone who is here can't be asked, or null when they can. */
fun busyWords(status: PlayerStatus): String? = when (status) {
    PlayerStatus.IN_MATCH -> "Playing"
    PlayerStatus.SEARCHING -> "Finding a match"
    PlayerStatus.AT_TABLE -> "At a table"
    else -> null
}

/** What became of an invite, in words; null when there is nothing to add to what shows. */
fun resultWords(result: String, name: String): String? = when (result) {
    "declined" -> "$name can't play just now."
    "no-answer" -> "No answer from $name."
    "away" -> "$name has just left. You can leave them an invite."
    "busy" -> "$name is busy at another table."
    "wait" -> "You asked $name a moment ago. Give them some time."
    "already" -> "Your invite is already waiting for $name."
    "too-many" -> "That's a lot of invites. Try again later."
    "full" -> "Your table is full."
    "no-name" -> "Choose another name first, so they know who is asking."
    "gone" -> "They can't be invited any more."
    else -> null
}

/** How often a screen that shows them asks who is here. */
const val PLAYERS_REFRESH_MS = 15_000L
private const val SEATS = 4

/** Not thread-safe, like the session: one thread. [show] gets every change. */
class Players(
    private val host: PlayersHost,
    private val now: () -> Long = System::currentTimeMillis,
    private val show: (PlayersView) -> Unit,
) {
    var view = PlayersView()
        private set(value) {
            if (field == value) return
            field = value
            show(value)
        }

    private var model = initialGameModel
    private var next = listOf<PlayerEntry>() // to invite as soon as our table is open
    private var sharing = false // the same, for its link
    private var live = listOf<InviteCard.Live>()
    private var left = listOf<WaitingInvite>()
    private var shared = false // its link is out, so somebody may still come
    private var back = listOf<WaitingInvite>() // to invite back, before we know whether they are here

    private val atTable: Boolean get() = isWaitingTable(model)

    /** Nobody is coming to the table we opened to ask them to: back to the start screen as it was. */
    private fun giveUpIfAlone() {
        if (view.open && atTable && model.members.size == 1 && view.asked.isEmpty() && next.isEmpty() && !shared) host.leaveTable()
    }

    fun close() {
        next = emptyList()
        sharing = false
        shared = false
        view = view.copy(open = false)
    }

    fun refresh() {
        if (atTable || back.isNotEmpty() || host.atHome()) host.send(PlayerCommand.GetPlayers)
    }

    /** We are connected (again): what was asked before that is lost. */
    fun connected() {
        forgetLive()
        refresh()
    }

    /** No connection: nothing we know is still true. */
    fun offline() {
        if (!atTable) close()
        forgetLive()
        view = view.copy(online = null)
    }

    private fun forgetLive() {
        live = emptyList()
        view = view.copy(asked = emptyList(), card = view.card.takeIf { it is InviteCard.Left })
    }

    fun tableChanged(model: GameModel) {
        val wasAtTable = atTable
        val newcomer = wasAtTable && model.members.any { it !in this.model.members }
        val moved = model.members.size != this.model.members.size
        this.model = model
        val playing = model.phase != GamePhase.FINISHED &&
            (model.seatNames != null || model.online || model.search != null)
        if (playing) {
            close()
            view = view.copy(asked = emptyList())
            return
        }
        if (atTable) {
            if (moved) refresh() // the list leaves out who sits here
            if (newcomer && view.open) host.chime()
            val waiting = next
            next = emptyList()
            waiting.forEach(::invite)
            if (sharing) {
                sharing = false
                share()
            }
        } else {
            view = view.copy(asked = emptyList())
            if (wasAtTable && view.open) close()
        }
        showNext()
    }

    fun handle(event: PlayerEvent) {
        when (event) {
            is PlayerEvent.PlayersOnline -> {
                view = view.copy(online = event.count)
                refresh()
            }
            is PlayerEvent.Players -> {
                view = view.copy(players = event.players, you = event.you, loaded = true)
                inviteBack()
            }
            is PlayerEvent.InviteResult -> {
                if (event.result != "sent") view = view.copy(asked = view.asked.filter { it.id != event.to })
                val name = view.players.firstOrNull { it.id == event.to }?.name
                if (event.result == "left" || event.result == "already") {
                    view = view.copy(players = view.players.map { if (it.id == event.to) it.copy(invited = true) else it })
                    if (event.result == "left") host.say("Invite left for ${name ?: "them"}.")
                }
                tell(resultWords(event.result, name ?: "They"))
                refresh()
                if (event.result != "sent") giveUpIfAlone()
            }
            is PlayerEvent.InviteAnswer -> {
                val asked = view.asked.firstOrNull { it.id == event.id }
                view = view.copy(asked = view.asked - setOfNotNull(asked))
                if (asked != null) tell(resultWords(event.answer, asked.name))
                refresh()
                if (event.answer != "accepted") giveUpIfAlone()
            }
            is PlayerEvent.Invited -> {
                live = live + InviteCard.Live(event, now())
                showNext()
            }
            is PlayerEvent.InviteOver -> {
                live = live.filter { it.invite.invite != event.invite }
                if ((view.card as? InviteCard.Live)?.invite?.invite == event.invite) {
                    view = view.copy(card = null)
                    showNext()
                }
            }
            is PlayerEvent.LeftInvites -> {
                left = event.invites
                showNext()
            }
            is PlayerEvent.PlayerBlocked -> {
                view = view.copy(players = view.players.filter { it.id != event.id }, asked = view.asked.filter { it.id != event.id })
                // Somebody at our table: the block is kept, so they can go.
                if (event.id in model.members && model.isHost) host.removeFromTable(event.id)
                tell("Blocked. You won't see each other any more.")
                refresh()
                giveUpIfAlone()
            }
            is PlayerEvent.Listed -> Unit // nothing here asks for it
        }
    }

    // --- what the player does ---

    fun invite(player: PlayerEntry) {
        if (view.asked.any { it.id == player.id }) return
        view = view.copy(status = "")
        if (!atTable) {
            val first = next.isEmpty()
            view = view.copy(open = true)
            if (next.none { it.id == player.id }) next = next + player
            if (first && !sharing) host.openTable()
            return
        }
        if (view.asked.size + model.members.size >= SEATS) return tell("Every seat is taken or asked for.")
        if (!host.send(PlayerCommand.InvitePlayer(player.id))) return tell("Still connecting. Try again.")
        view = view.copy(asked = view.asked + Asked(player.id, player.name))
        host.say("${player.name} is asked to your table.")
    }

    /** [whom]: an id from the list, or somebody at our table by their address there. The server's answer does the rest. */
    fun block(whom: String) {
        if (!host.send(PlayerCommand.BlockPlayer(whom))) tell("Still connecting. Try again.")
    }

    /** What we last said about an invite has been read. */
    fun forgetNews() {
        view = view.copy(status = "")
    }

    fun leaveInvite(id: String) {
        view = view.copy(status = "")
        if (!host.send(PlayerCommand.LeaveInvite(id))) tell("Still connecting. Try again.")
    }

    fun share() {
        val room = model.roomName
        if (atTable && room != null) {
            shared = true
            return host.shareTable(room)
        }
        val first = next.isEmpty() && !sharing
        view = view.copy(open = true)
        sharing = true
        if (first) host.openTable()
    }

    /** The card's main button, or its other one. */
    fun answer(yes: Boolean) {
        val card = view.card ?: return
        view = view.copy(card = null)
        when (card) {
            is InviteCard.Live -> {
                live = live - card
                if (yes) {
                    close()
                    host.joinTable(card.invite.table)
                    return
                }
                host.send(PlayerCommand.DeclineInvite(card.invite.invite))
            }
            is InviteCard.Left -> if (yes) {
                back = card.invites.take(SEATS - 1)
                host.connect()
                refresh()
                return
            }
        }
        showNext()
    }

    /** The player took the seat a notification or a link brought them to: the invites left for them have done their work. */
    fun answeredElsewhere() {
        seen(left)
        left = emptyList()
    }

    // To our table when they are here, and otherwise an invite left for them.
    private fun inviteBack() {
        val wanted = back
        back = emptyList()
        for (one in wanted) {
            val player = view.players.firstOrNull { it.id == one.id }
            // Someone away too long to be in the list can still be left one. The server says if they can't.
            if (player?.status == PlayerStatus.AVAILABLE) invite(player) else leaveInvite(one.id)
        }
    }

    private fun tell(text: String?) {
        if (text == null) return
        view = view.copy(status = text)
        host.say(text)
    }

    private fun seen(invites: List<WaitingInvite>) = invites.forEach { host.send(PlayerCommand.SeenLeftInvite(it.id)) }

    /** A live invite can come anywhere outside a match. The ones left for us wait for the start screen. */
    fun showNext() {
        if (view.card != null) return
        live = live.filter { it.until > now() }
        val card = live.firstOrNull() ?: if (left.isNotEmpty() && !view.open && host.atHome()) {
            InviteCard.Left(left).also {
                seen(left)
                left = emptyList()
            }
        } else null
        if (card == null) return
        view = view.copy(card = card)
        host.chime()
        host.say("${card.title}. ${card.detail}.")
    }
}

/** We wait at a friends' table. */
fun isWaitingTable(model: GameModel): Boolean =
    model.phase == GamePhase.LOBBY && !model.online && model.roomName != null
