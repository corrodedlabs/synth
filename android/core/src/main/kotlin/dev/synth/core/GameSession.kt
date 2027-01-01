// Port of app/src/game/GameSession.ts, plus the session lifecycle that lives
// in app/src/game/GameState.ts on the web (start or reuse a session, rejoin
// retry behind the reconnecting state, leave match). Rendering is not ported.
// Keep in step with both.
package dev.synth.core

import java.security.SecureRandom
import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Job
import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.channels.ReceiveChannel
import kotlinx.coroutines.coroutineScope
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.withTimeoutOrNull

// --- the outside world ---

/** Why there is no connection, in the network's own words: for the log, never for the player. */
class SocketError(message: String) : Exception(message)

fun interface GameSocketFactory {
    /**
     * Opens a connection and returns once it is usable. Throws [SocketError]
     * when it cannot connect. Must time out on its own and must be
     * cancellable: a retry waits on this call.
     */
    suspend fun connect(url: String): GameSocket
}

interface GameSocket {
    /**
     * Incoming text frames, in order. Closing this channel (with or without a
     * cause) is the failure signal: frames already buffered are still read
     * first, then the session sees the disconnect. Use an unbounded channel,
     * so that a burst of frames is never dropped.
     */
    val incoming: ReceiveChannel<String>
    val isOpen: Boolean

    /** Queues a text frame. On a dead connection this drops it and must not throw. */
    fun send(text: String)

    /** Closes on purpose, flushing queued frames. [incoming] need not close: nobody reads it after this. */
    fun close()

    /** Severs the wire as a phone's OS would: [incoming] closes, so the session walks the disconnect path. */
    fun drop()
}

data class StoredMatch(val email: String, val name: String)

/** The friends' table we are waiting at, and when (epoch ms) the server last had us there. */
data class StoredLobby(val email: String, val room: String, val at: Long)

/**
 * The seat given up while its connection was gone, or before the server answered: a match's, or a waiting table's
 * when there is a [room]. [told] is whether the server has heard it since, and [at] (epoch ms) when that changed.
 */
data class LeftSeat(val email: String, val room: String?, val at: Long, val told: Boolean)

// Replaces localStorage. Identity persists across launches so a reconnecting
// app presents the same email and gets its seat back; activeMatch tells the
// next launch that there is a match worth rejoining, and lobby a table.
interface SessionStore {
    var playerId: String?

    // The secret that proves playerId is ours, so knowing or guessing the ID isn't enough to take our seat.
    // It goes only to the game server, which keeps a hash of it.
    var playerKey: String?

    // Tells our table from another player's of the same name. It's kept, so an invite link still works when
    // we open the table again. Everyone sees it, so it must say nothing about our ID.
    var tableTag: String?
    var playerName: String?
    var activeMatch: String?
    var lobby: StoredLobby?
    var left: LeftSeat?
}

/** Where a session has its player. */
enum class SessionPlace { MATCH, LOBBY, SEARCH, NONE }

interface SessionCallbacks {
    // Must apply gameReducer synchronously: getModel is read straight after.
    fun dispatch(action: GameAction)
    fun getModel(): GameModel
    fun getPacing(): GamePacingProfile
    fun status(text: String)

    // A live deal is landing: show the dealer's shuffle (first packet only)
    // and the packets going round. Returns how long to hold our cards back.
    fun presentDeal(firstBidder: PlayerIndex, firstPacket: Boolean): Long = 0

    // a table-mate's emote, already translated to a view seat
    fun emote(seat: PlayerIndex, emote: String)

    // a bid, trump or card is due from this view seat by deadline (System.currentTimeMillis())
    fun turnTimer(seat: PlayerIndex, deadline: Long) {}

    // the next hand deals itself at this moment unless the host does it first
    fun dealTimer(deadline: Long) {}

    // this view seat's time ran out: what the server picks for them follows
    fun timedOut(seat: PlayerIndex) {}

    // the server dealt the next hand, which was ours to deal
    fun dealtForUs() {}

    // Another device is playing as us now: this session is over, and mustn't be started again unasked, or the
    // two would take the seat from each other for ever.
    fun replaced(place: SessionPlace) {}

    // someone abandoned (display name) — show the replace-or-end choice
    fun seatAbandoned(name: String)

    // the abandoned seat got a bot (or the decision resolved elsewhere)
    fun seatResolved()

    // the standings arrived
    fun standings(data: StandingsData) {}

    // Hold the player on a screen with no create/join actions until this is
    // null, on the way back to a match or a waiting table: a second table
    // under the same identity would corrupt both matches.
    fun reconnecting(to: SessionPlace?)

    // The server refuses this client. Retries have stopped; the stored match
    // is kept so the updated app can still rejoin it.
    fun updateRequired(minVersion: Int)

    // The server didn't take the card we had already laid down. It's back in the hand, and this is why.
    fun cardReturned(reason: String) {}

    // No connection could be made. The player has been told in plain words; this is the reason in the network's own,
    // for the log.
    fun connectFailed(reason: String) {}

    // a table we asked to join turned us away (gone or full since the link was opened)
    fun joinRefused(roomName: String) {}

    // who is here, and invites, which never wait for the table's pacing
    fun players(event: PlayerEvent) {}

    // the server knows who we are, and hears from us from now on
    fun connected() {}

    // the connection we had, or were trying for, is gone
    fun offline() {}
}

data class TableStatus(val state: TableState, val seated: Int)

/**
 * Asks the server what an invite link's table is up to, on a connection of its own with no user behind it,
 * before the start screen offers to join. Null when the server can't say in time: the join is then offered
 * as before, and a refused join still lands back on the start screen.
 */
suspend fun checkTable(factory: GameSocketFactory, url: String, roomName: String, timeoutMs: Long = 4_000): TableStatus? =
    withTimeoutOrNull(timeoutMs) {
        val socket = try {
            factory.connect(url)
        } catch (e: CancellationException) {
            throw e
        } catch (_: Exception) {
            return@withTimeoutOrNull null
        }
        try {
            socket.send(encodeCommand(ClientCommand.RoomStatus(roomName)))
            for (frame in socket.incoming) {
                val event = decodeServerEvent(frame)
                if (event is ServerEvent.RoomStatus && event.roomName == roomName) {
                    return@withTimeoutOrNull TableStatus(event.state, event.seated)
                }
            }
            null
        } finally {
            socket.close()
        }
    }

/** Under the join button: how many seats are left. */
fun seatsNote(seated: Int): String {
    val free = maxOf(0, 4 - seated)
    return if (free == 1) "One seat left" else "$free seats free"
}

/** Why an invite link's table can't be joined, and what to do instead. The web's unavailableNote says the same. */
fun unavailableNote(roomName: String, state: TableState): String {
    val table = "“$roomName”"
    val reason = when (state) {
        TableState.FULL -> "$table is full."
        TableState.PLAYING -> "The match at $table has already started."
        TableState.FINISHED -> "The match at $table has finished."
        TableState.CLOSED -> "$table was closed by its host."
        else -> "$table isn't open any more."
    }
    return "$reason Play online, or open a table of your own."
}

// What the session should do once the socket is up.
enum class SessionIntent { CREATE_ROOM, FIND_MATCH, REJOIN, JOIN, RETURN, STANDINGS }

enum class AbandonChoice { REPLACE, CLOSE }

private class Correction(val reason: String, val mustTrump: Boolean)

// App-level liveness ping so hosting proxies (fly.io) don't cull a quiet lobby socket.
const val PING_INTERVAL_MS = 25_000L

// A card sent this close to the deadline could cross the one the server plays for us.
const val TURN_MARGIN_MS = 400L

// A moment after connect-user for a refusal to arrive before we ask for anything. The server answers it with
// user-connected, which sayWeLeft waits for; here the time alone decides.
const val CONNECT_BEAT_MS = 300L

const val REJOIN_RETRY_MS = 3_000L

// Tries before a player who has just pressed something is told we can't get through, and the wait between them.
// CONNECT_TRIES and connectPatiently in GameSession.ts are the same.
private const val CONNECT_TRIES = 3
const val CONNECT_RETRY_MS = 1_000L

// Longer than a slow connection takes. A server too old to know set-name never says.
const val NAME_WAIT_MS = 1_500L

// A little over the server's gap between one player's emotes. Two taps this far apart can still reach it
// closer together on a bad connection, and it would drop the second after we had already shown it.
const val EMOTE_GAP_MS = 300L

// The server keeps a seat for 5 minutes. An app opened long after that starts afresh, with nothing to explain.
private const val LOBBY_WORTH_RETURNING_MS = 15 * 60_000L

// The server gives up an unfinished match after 6 hours at most, so an older note has nothing left to leave.
private const val LEFT_MATCH_MS = 12 * 3_600_000L

// Once told, the server can take a moment to free the seat. After this it's something else that holds us.
private const val LEFT_TOLD_MS = 5 * 60_000L

// How long the server may take to answer when we say that we left.
private const val ANSWER_WAIT_MS = 10_000L

// How often to ask for a seat, a second apart, while the one we left is not yet free.
private const val LEAVE_TRIES = 20

private const val MAX_PLAYERS = 4

// What the player hears whatever went wrong with the connection. GameSession.ts's NO_ANSWER says the same.
private const val NO_ANSWER = "The game isn't answering. Check your connection and try again."

private fun timeWords(seconds: Int): String {
    val minutes = (seconds + 30) / 60
    return if (seconds < 60) "$seconds seconds" else if (minutes == 1) "a minute" else "$minutes minutes"
}

private fun startRefusedNote(away: List<String>): String {
    val names = if (away.size > 1) "${away.dropLast(1).joinToString(", ")} and ${away.last()}" else away.first()
    return "$names ${if (away.size > 1) "are" else "is"} away. Wait for them, or remove them from the table."
}

private fun randomLetters(count: Int): String {
    val alphabet = "abcdefghijklmnopqrstuvwxyz0123456789"
    return (1..count).map { alphabet.random() }.joinToString("")
}

private fun randomPlayerId(): String = randomLetters(6)

private fun randomTableTag(): String = randomLetters(3)

private fun randomPlayerKey(): String =
    ByteArray(16).also { SecureRandom().nextBytes(it) }.joinToString("") { "%02x".format(it) }

/**
 * One player's connection to the game server, across reconnects.
 *
 * Not thread-safe, like the JS it mirrors: call it from one thread and give it
 * a [scope] confined to that thread (on Android, a scope on Dispatchers.Main).
 * Callbacks arrive there too.
 */
class GameSession(
    private val callbacks: SessionCallbacks,
    private val socketFactory: GameSocketFactory,
    private val store: SessionStore,
    private val serverUrl: String,
    private val scope: CoroutineScope,
    private val newPlayerId: () -> String = ::randomPlayerId,
    private val newPlayerKey: () -> String = ::randomPlayerKey,
    private val newTableTag: () -> String = ::randomTableTag,
) {
    private var socket: GameSocket? = null
    private var sessionJob: Job? = null
    private var retryJob: Job? = null
    private var emoteCooldown: Job? = null
    // The web's `session !== null`: true from start until the session dies.
    private var live = false
    private var reconnecting: SessionPlace? = null
    private var requiredVersion: Int? = null
    private var pendingIntent: SessionIntent = SessionIntent.STANDINGS
    private var pendingJoinRoom: String? = null
    private var silentStandings = false
    // the server has said that it knows us, on this connection
    private var known = false

    // what the players of this connection go by, as player-names told it, and ourselves from the start
    private var names: Map<String, String> = emptyMap()
    // what the server calls us, once it has said; a table waits for its answer, to be called the same
    private var nameHere: String? = null
    private var namesAsked = 0
    private var tableWaits: Job? = null

    private var myServerIndex = 0
    // the same, as soon as the server says it: events wait their turn in the queue, and clocks don't
    private var seatNow: Int? = null
    // the hand is over and the next isn't dealt, going by what has arrived: a clock is then for the deal
    private var betweenHands = false
    private var askedNextHand = false
    // named as away in the refusal of our start; the server says it again right after, in the words older apps know
    private var saidAway: List<String> = emptyList()
    private var inRoom = false
    // Play online: the server has us in its pool, and has not seated us yet
    private var searching = false
    // find-match is sent and not called off by the server: it may seat us even after we gave up the search
    private var searchAsked = false
    private var joinedRoomName: String? = null
    private var leaveTries = 0
    private var cardsInTrick = 0
    private var trickPoints = 0
    private var pointsTaken = mutableListOf(0, 0, 0, 0) // accumulated per view index
    private val locallyPlayed = mutableSetOf<String>()

    // When our awaited bid, trump or card is due (System.currentTimeMillis()), stamped as the frame arrives rather than when
    // the table's pacing reaches it.
    @Volatile private var myDeadline: Long? = null
    private var chosenTrump: Suit? = null
    private var justExposed = false // we called for the trump, must trump if able
    private var correcting: Correction? = null // the table is asked for again, to put right a card that wasn't taken

    var email: String = ""
        private set
    var displayName: String = ""
        private set
    var roomName: String = ""
        private set

    // game points the table we create will play to (quick 2 / classic 6)
    var tableTarget = 6
    var standingsWindow: StandingsWindow = StandingsWindow.WEEK

    // --- stored identity ---

    // the match (email + display name) the previous launch was playing, if any
    fun storedActiveMatch(): StoredMatch? {
        val stored = store.activeMatch
        if (stored.isNullOrEmpty()) return null
        return StoredMatch(stored, store.playerName ?: NO_NAME)
    }

    // the table the previous launch was waiting at, while it can still be there
    fun storedLobby(): StoredLobby? {
        val stored = store.lobby ?: return null
        if (System.currentTimeMillis() - stored.at <= LOBBY_WORTH_RETURNING_MS) return stored
        store.lobby = null
        return null
    }

    // the seat we gave up, while the server can still have us in it
    private fun leftSeat(): LeftSeat? {
        val left = store.left ?: return null
        val worth = if (left.told) LEFT_TOLD_MS else if (left.room != null) LOBBY_WORTH_RETURNING_MS else LEFT_MATCH_MS
        if (System.currentTimeMillis() - left.at <= worth) return left
        store.left = null
        return null
    }

    private fun persistentPlayerId(): String {
        val existing = store.playerId
        if (!existing.isNullOrEmpty()) return existing
        return newPlayerId().also { store.playerId = it }
    }

    private fun persistentPlayerKey(): String {
        val existing = store.playerKey
        if (!existing.isNullOrEmpty()) return existing
        return newPlayerKey().also { store.playerKey = it }
    }

    private fun persistentTableTag(): String {
        val existing = store.tableTag
        if (!existing.isNullOrEmpty()) return existing
        return newTableTag().also { store.tableTag = it }
    }

    // --- starting a session ---

    fun createTable(playerName: String, target: Int = 6) =
        startSession(playerName, SessionIntent.CREATE_ROOM, tableTarget = target)

    // Play online: the server looks for people searching right now, and fills
    // the seats it can't with bots. Everything after the search is a match
    // like any other.
    fun findMatch(playerName: String) = startSession(playerName, SessionIntent.FIND_MATCH)

    // the launch found an interrupted match: reconnect under the exact email
    // that holds the seat and ask for the snapshot
    fun rejoinMatch(playerName: String, email: String) =
        startSession(playerName, SessionIntent.REJOIN, rejoinEmail = email)

    // The same for a friends' table we were waiting at.
    fun returnToTable(playerName: String, email: String, roomName: String) =
        startSession(playerName, SessionIntent.RETURN, joinRoom = roomName, rejoinEmail = email)

    // The player wants the seat back from the other device that took it.
    fun playHere(playerName: String, place: SessionPlace) {
        val match = storedActiveMatch()
        val lobby = storedLobby()
        when {
            match != null -> rejoinMatch(match.name, match.email)
            lobby != null -> returnToTable(playerName, lobby.email, lobby.room)
            place == SessionPlace.SEARCH -> findMatch(playerName)
            place == SessionPlace.MATCH -> callbacks.status("That match has ended.")
        }
    }

    // An invite link: connect and sit straight down at the named table.
    fun joinByLink(playerName: String, roomName: String) =
        startSession(playerName, SessionIntent.JOIN, joinRoom = roomName)

    // The standings panel: ask over the live session, or connect for it.
    fun showStandings(playerName: String, window: StandingsWindow = StandingsWindow.WEEK) {
        startSession(playerName, SessionIntent.STANDINGS, standingsWindow = window, silent = false)
    }

    // Background warm-up on the start screen: connects quietly and fetches standings without
    // showing errors or leaving IDLE if offline.
    fun warmStandings(playerName: String, window: StandingsWindow = StandingsWindow.WEEK) {
        if (inRoom || searching || reconnecting != null) return
        if (live) {
            // They may have typed their name since this connection was made, and without one nobody sees them.
            if (isRealName(playerName)) rename(playerName)
            return
        }
        startSession(playerName, SessionIntent.STANDINGS, standingsWindow = window, silent = true)
    }

    private fun startSession(
        playerName: String,
        intent: SessionIntent,
        joinRoom: String? = null,
        rejoinEmail: String? = null,
        tableTarget: Int? = null,
        standingsWindow: StandingsWindow = StandingsWindow.WEEK,
        silent: Boolean = false,
    ) {
        requiredVersion?.let {
            if (!silent) callbacks.updateRequired(it)
            return
        }
        leaveTries = 0
        if (live) {
            // The name may have been edited since this connection was made.
            rename(playerName)
            if (socket == null) {
                // Handshake is still in flight (e.g. from background standings warm-up):
                // upgrade the pending intent so the user's tap runs the instant the socket opens.
                pendingIntent = intent
                pendingJoinRoom = joinRoom
                if (tableTarget != null) this.tableTarget = tableTarget
                if (intent == SessionIntent.STANDINGS) {
                    this.standingsWindow = standingsWindow
                    if (!silent) silentStandings = false
                } else {
                    silentStandings = false
                    callbacks.dispatch(GameAction.PhaseChanged(GamePhase.CONNECTING))
                    callbacks.status("Connecting…")
                }
                return
            }
            // already connected (e.g. after the standings) — just issue the new intent
            silentStandings = false
            if (!inRoom) pendingIntent = intent
            if (intent == SessionIntent.CREATE_ROOM) {
                if (tableTarget != null) this.tableTarget = tableTarget
                createRoom()
            } else if (intent == SessionIntent.JOIN && joinRoom != null) {
                join(joinRoom)
            } else if (intent == SessionIntent.FIND_MATCH) {
                startSearch()
            } else if (intent == SessionIntent.STANDINGS) {
                requestStandings(standingsWindow)
            }
            return
        }

        retryJob?.cancel()
        live = true
        known = false
        myServerIndex = 0
        seatNow = null
        betweenHands = false
        askedNextHand = false
        saidAway = emptyList()
        inRoom = false
        searching = false
        searchAsked = false
        joinedRoomName = null
        correcting = null
        this.standingsWindow = standingsWindow
        pendingIntent = intent
        pendingJoinRoom = joinRoom
        silentStandings = silent
        names = emptyMap()
        nameHere = null
        namesAsked = 0
        tableWaits?.cancel()
        resetHandState()

        val id = persistentPlayerId()
        val name = playerName.trim { isJsSpace(it) }
        takeName(name)
        // a rejoining client must present exactly the email that holds the seat
        email = rejoinEmail ?: "${slugify(name)}-$id@game.local"
        learnNames(mapOf(email to givenName))
        this.tableTarget = tableTarget ?: 6

        sessionJob = scope.launch { program() }
    }

    private fun takeName(name: String) {
        displayName = name.ifEmpty { NO_NAME }
        if (!inRoom) nameTable()
        if (isRealName(name)) store.playerName = name
    }

    private fun nameTable() {
        roomName = "${(nameHere ?: displayName).ifEmpty { NO_NAME }}'s table #${persistentTableTag()}"
    }

    /** Goes by another name from here on, also in the middle of a match. The email stays until the connection ends. */
    fun rename(playerName: String) {
        val name = playerName.trim { isJsSpace(it) }
        if (name.ifEmpty { NO_NAME } == displayName) return
        nameHere = null
        takeName(name)
        learnNames(mapOf(email to givenName))
        if (socket != null) sendName()
    }

    // as the server has it: "" when there is none to show
    private val givenName: String get() = if (isRealName(displayName)) displayName else ""

    private fun learnNames(news: Map<String, String>) {
        val known = names + news
        if (known == names) return
        names = known
        callbacks.dispatch(GameAction.NamesChanged(names))
    }

    private fun sendName() {
        namesAsked++
        send(ClientCommand.SetName(givenName))
    }

    // Stops everything for good, keeping the stored match: for when the owner
    // of this session goes away.
    fun destroy() {
        retryJob?.cancel()
        teardown()
        setReconnecting(null)
    }

    private fun teardown() {
        if (live) callbacks.offline()
        live = false
        known = false
        searching = false
        tableWaits?.cancel()
        sessionJob?.cancel()
        sessionJob = null
        socket?.close()
        socket = null
    }

    private fun setReconnecting(to: SessionPlace?) {
        if (reconnecting == to) return
        reconnecting = to
        callbacks.reconnecting(to)
    }

    // where this session has its player now, or is taking them
    private fun place(): SessionPlace = when {
        callbacks.getModel().phase == GamePhase.FINISHED -> SessionPlace.NONE
        searching -> SessionPlace.SEARCH
        inRoom -> if (callbacks.getModel().phase == GamePhase.LOBBY) SessionPlace.LOBBY else SessionPlace.MATCH
        pendingIntent == SessionIntent.REJOIN -> SessionPlace.MATCH
        pendingIntent in setOf(SessionIntent.CREATE_ROOM, SessionIntent.JOIN, SessionIntent.RETURN) -> SessionPlace.LOBBY
        else -> SessionPlace.NONE
    }

    // Another device is playing as us. Everything here stops until the player asks for the seat back.
    private fun playingElsewhere() {
        val place = place()
        retryJob?.cancel()
        teardown()
        setReconnecting(null)
        if (place == SessionPlace.NONE) return // nothing here to stop: the start screen, or a match that is over
        callbacks.dispatch(GameAction.PhaseChanged(GamePhase.IDLE))
        callbacks.status("")
        callbacks.replaced(place)
    }

    // --- lobby input (called from the UI) ---

    fun createRoom() {
        if (socket == null || inRoom) return
        tableWaits?.cancel()
        if (namesAsked == 0) return makeRoom()
        tableWaits = scope.launch {
            delay(NAME_WAIT_MS)
            makeRoom()
        }
    }

    private fun makeRoom() {
        nameTable()
        send(ClientCommand.MakeRoom(email, roomName, tableTarget))
    }

    // Play online over the live connection: the server forms the group and
    // says how it is going.
    private fun startSearch() {
        if (socket == null || inRoom || searching) return
        searching = true
        searchAsked = true
        callbacks.status("")
        callbacks.dispatch(GameAction.SearchStarted)
        send(ClientCommand.FindMatch(email))
    }

    // Back to the start screen at once. Should the group have formed before
    // the server reads this, the room-members that follows still seats us:
    // the server's word on where we are wins.
    fun cancelSearch() {
        if (socket == null || !searching) return
        searching = false
        callbacks.status("")
        send(ClientCommand.CancelSearch(email))
        callbacks.dispatch(GameAction.SearchEnded)
    }

    // Stop waiting: whoever is in the group plays, with bots in the empty seats.
    fun playBotsNow() {
        if (socket == null || !searching) return
        send(ClientCommand.PlayBotsNow(email))
    }

    fun join(roomName: String) {
        if (socket == null || inRoom) return
        joinedRoomName = roomName
        send(ClientCommand.JoinRoom(roomName, email))
        callbacks.status("Joining the table…")
    }

    /** Up from a waiting table to sit down at another. The server frees the old seat as it gives us the new one. */
    fun standUp() {
        if (inRoom && callbacks.getModel().phase == GamePhase.LOBBY) exitRoom("")
    }

    /** Whether it went: false until the server knows us. */
    fun sendAboutPlayers(command: PlayerCommand): Boolean {
        if (!known || socket?.isOpen != true) return false
        send(command)
        return true
    }

    fun leaveRoom() {
        val room = callbacks.getModel().roomName
        if (socket == null || !inRoom || room == null) return
        send(ClientCommand.LeaveRoom(room, email))
    }

    fun kick(targetEmail: String) {
        val model = callbacks.getModel()
        val room = model.roomName
        if (socket == null || !model.isHost || room == null) return
        if (targetEmail == email) return
        send(ClientCommand.KickFromRoom(room, email, targetEmail))
    }

    /** The server moves them across from us, and whoever sat there to the seat they leave. */
    fun makePartner(targetEmail: String) {
        val model = callbacks.getModel()
        val room = model.roomName
        if (socket == null || !model.isHost || room == null) return
        send(ClientCommand.MakePartner(room, email, targetEmail))
    }

    fun addBot(seat: Int? = null) {
        val model = callbacks.getModel()
        val room = model.roomName
        if (socket == null || !model.isHost || room == null || model.members.size >= MAX_PLAYERS) return
        send(ClientCommand.AddBot(room, seat))
    }

    fun startGame() {
        val model = callbacks.getModel()
        val room = model.roomName
        if (socket == null || !model.isHost || room == null || model.members.size != MAX_PLAYERS) return
        send(ClientCommand.StartGame(room))
        callbacks.status("Starting…")
    }

    // --- player input (called from the UI when the server is waiting on us) ---

    fun submitBid(bid: BidValue) {
        if (callbacks.getModel().pendingRequest !is PendingRequest.Bid || socket == null) return
        send(ClientCommand.PutBid(email, bid))
        callbacks.dispatch(GameAction.RequestCleared)
    }

    fun bid(value: Int) = submitBid(BidValue.Amount(value))

    fun pass() = submitBid(BidValue.Pass)

    fun chooseTrump(suit: Suit) {
        if (callbacks.getModel().pendingRequest !is PendingRequest.Trump || socket == null) return
        chosenTrump = suit
        send(ClientCommand.SelectTrump(email, suit))
        callbacks.dispatch(GameAction.RequestCleared)
    }

    fun playCard(card: CardModel): Boolean {
        if (socket == null || !isLegalPlay(callbacks.getModel(), card)) return false
        // Past the deadline the server is choosing for us: a card sent now would cross the one it plays.
        val deadline = myDeadline
        if (deadline != null && System.currentTimeMillis() >= deadline - TURN_MARGIN_MS) return false
        send(ClientCommand.PlayCard(email, card))
        myDeadline = null
        locallyPlayed.add(card.id)
        // Render our own play immediately; the server's broadcast is deduped below.
        callbacks.dispatch(GameAction.CardPlayed(card, 0))
        callbacks.dispatch(GameAction.RequestCleared)
        return true
    }

    fun exposeTrump() {
        if (socket == null || !canExposeTrump(callbacks.getModel())) return
        justExposed = true
        send(ClientCommand.ExposeTrump(email))
        callbacks.dispatch(GameAction.RequestCleared)
    }

    // Acting host only, between hands: ask the server to deal the next one.
    // (The duty moves to the next human if the original host's seat was
    // replaced by a bot.)
    fun nextHand() {
        val model = callbacks.getModel()
        if (
            socket == null ||
            actingHostEmail(model.members) != email ||
            model.phase != GamePhase.HAND_FINISHED
        ) {
            return
        }
        askedNextHand = true
        send(ClientCommand.NextHand(email))
    }

    fun requestStandings(window: StandingsWindow = standingsWindow) {
        standingsWindow = window
        send(ClientCommand.GetStandings(email, window))
    }

    private fun slugify(name: String): String = name.lowercase()
        .replace(Regex("[^a-z0-9]+"), "-")
        .replace(Regex("^-+|-+\\z"), "")
        .ifEmpty { "player" }

    // Persist a claimed display name locally and register it with the server's
    // standings table under the same persistent player id.
    fun claimName(playerName: String) {
        val clean = playerName.trim { isJsSpace(it) }
        if (!isRealName(clean)) return
        rename(clean)
        send(ClientCommand.GetStandings(email, standingsWindow))
    }

    // Answer the abandon gate: keep playing with a bot, or end the match.
    fun resolveAbandon(choice: AbandonChoice) {
        if (socket == null) return
        send(
            when (choice) {
                AbandonChoice.REPLACE -> ClientCommand.ReplaceWithBot(email)
                AbandonChoice.CLOSE -> ClientCommand.CloseGame(email)
            }
        )
    }

    // Walking out on purpose: the server aborts the match for everyone at
    // once instead of granting our seat a reconnect grace window. Then reset
    // to the start screen; the next create/browse builds a fresh connection.
    fun leaveMatch() {
        if (!live) return
        leaveGame()
        retryJob?.cancel()
        teardown()
        callbacks.dispatch(GameAction.RoomLeft)
        callbacks.status("You left the match.")
        setReconnecting(null)
    }

    // Give up, from the reconnecting screen, on the match or the table we were
    // on our way back to. A retry may be mid-flight (its socket may even be
    // live again): it's said there if so, and on the next connection if not.
    fun stopReturning() {
        retryJob?.cancel()
        val lobby = store.lobby
        val wasMatch = store.activeMatch != null
        if (wasMatch) {
            leaveGame()
        } else if (lobby != null) {
            store.left = LeftSeat(lobby.email, lobby.room, System.currentTimeMillis(), told = false)
            send(ClientCommand.LeaveRoom(lobby.room, lobby.email))
        }
        store.lobby = null
        teardown()
        callbacks.dispatch(GameAction.RoomLeft)
        callbacks.status(if (wasMatch) "You left the match." else "You left the table.")
        setReconnecting(null)
    }

    // The connection may be gone, or dead without our knowing. So it's written down too, and the next one says it.
    private fun leaveGame() {
        store.left = LeftSeat(store.activeMatch ?: email, null, System.currentTimeMillis(), told = false)
        store.activeMatch = null
        send(ClientCommand.LeaveGame(email))
    }

    // Asks for the table as the server has it.
    private fun correctTable(reason: String, mustTrump: Boolean = false) {
        if (correcting != null) return
        correcting = Correction(reason, mustTrump)
        send(ClientCommand.Rejoin(email))
    }

    // The match is over: back to the start screen on a fresh connection. The
    // web reloads the page here.
    fun goHome() {
        retryJob?.cancel()
        teardown()
        callbacks.dispatch(GameAction.RoomLeft)
        setReconnecting(null)
    }

    // Test bridge: sever the websocket the way a backgrounded phone's OS
    // does — the disconnect still arrives (unlike destroy()), so the session
    // walks the real disconnected → reconnect-screen → retry path.
    fun dropConnection() {
        socket?.drop()
    }

    // An app returning to the foreground pings at once: if the OS killed the
    // connection while we slept, the send surfaces the close now instead of
    // leaving a half-open socket lingering until the heartbeat.
    fun nudge() {
        if (socket?.isOpen == true) send(ClientCommand.Ping)
    }

    // A quick table emote. The server validates it, and we only need to be in a running match for it to
    // mean anything. It shows here at once, so the tap answers without waiting on the network. Returns
    // whether it went.
    fun sendEmote(emote: String): Boolean {
        val inMatch = when (callbacks.getModel().phase) {
            GamePhase.BIDDING, GamePhase.CHOOSING_TRUMP, GamePhase.PLAYING, GamePhase.HAND_FINISHED -> true
            else -> false
        }
        if (socket == null || !inMatch || emoteCooldown?.isActive == true) return false
        send(ClientCommand.SendEmote(email, emote))
        callbacks.emote(0, emote)
        emoteCooldown = scope.launch { delay(EMOTE_GAP_MS) }
        return true
    }

    private fun startTurnClock(seatOnServer: Int, seconds: Int) {
        val deadline = System.currentTimeMillis() + seconds * 1000L
        if (betweenHands) {
            myDeadline = null
            callbacks.dealTimer(deadline)
            return
        }
        val seat = (seatOnServer - (seatNow ?: return) + 4) % 4
        myDeadline = if (seat == 0) deadline else null
        callbacks.turnTimer(seat, deadline)
    }

    // Sees every event as it arrives. The session holds each one for the table's pacing, and what this returns
    // true for doesn't wait in that line: a clock, an emote (a live reaction rather than part of the game), a
    // name, or another device taking over.
    private fun arrived(event: ServerEvent): Boolean {
        when (event) {
            ServerEvent.SessionReplaced -> playingElsewhere()
            is ServerEvent.EmotePlayed -> showEmote(event)
            is ServerEvent.TurnTimer -> startTurnClock(event.seat, event.seconds)
            is ServerEvent.NameSet -> nameAnswered(event.name)
            is ServerEvent.PlayerNames -> learnNames(event.names)
            is PlayerEvent -> callbacks.players(event)
            ServerEvent.UserConnected -> if (!known) {
                known = true
                callbacks.connected()
            }
            else -> {
                when (event) {
                    is ServerEvent.RoomMembers -> seatNow = event.members.indexOf(email).takeIf { it >= 0 }
                    is ServerEvent.GameSnapshot -> {
                        seatNow = event.snapshot.yourSeat
                        betweenHands = event.snapshot.stage == SnapshotStage.BETWEEN_HANDS
                    }
                    is ServerEvent.HandResult -> betweenHands = true
                    is ServerEvent.HandDealt -> betweenHands = false
                    else -> {}
                }
                return false
            }
        }
        return true
    }

    private fun nameAnswered(name: String) {
        if (namesAsked > 0) namesAsked--
        if (namesAsked > 0) return // edited again since: only the last answer counts
        nameHere = name
        learnNames(mapOf(email to name))
        if (!inRoom) nameTable()
        if (tableWaits?.isActive == true) {
            tableWaits?.cancel()
            makeRoom()
        }
    }

    private fun showEmote(event: ServerEvent.EmotePlayed) {
        // until we are seated (rejoin still restoring), myServerIndex is
        // a default and the bubble would land at the wrong seat
        if (!inRoom) return
        val seat = toView(event.seat)
        // Our own showed when we sent it.
        if (seat != 0) callbacks.emote(seat, event.emote)
    }

    private fun send(command: ClientCommand) {
        socket?.send(encodeCommand(command))
    }

    private fun resetHandState() {
        cardsInTrick = 0
        trickPoints = 0
        pointsTaken = mutableListOf(0, 0, 0, 0)
        locallyPlayed.clear()
        chosenTrump = null
        justExposed = false
    }

    // Back to the start screen: reset lobby state so the user can play again
    // on the same connection.
    private fun exitRoom(message: String) {
        store.activeMatch = null
        store.lobby = null
        inRoom = false
        searching = false
        searchAsked = false
        pendingIntent = SessionIntent.STANDINGS
        joinedRoomName = null
        myServerIndex = 0
        resetHandState()
        callbacks.dispatch(GameAction.RoomLeft)
        callbacks.status(message)
    }

    // We have a seat at a waiting table, or in a running match: a drop or a later launch brings us back to it.
    // The server gives a player one seat, so this proves that the one we left is gone. A note that was never
    // delivered goes too, or it would take us out of this one.
    private fun waitingAt(room: String) {
        inRoom = true
        store.left = null
        store.lobby = StoredLobby(email, room, System.currentTimeMillis())
    }

    private fun playing() {
        store.left = null
        store.activeMatch = email
        store.lobby = null
    }

    // The session died: phase idle wipes the model, and the connection is
    // dropped. If our match or table is still there, hold the player on the
    // reconnecting state and keep retrying (GameState's idle handling).
    private fun goIdle() {
        callbacks.dispatch(GameAction.PhaseChanged(GamePhase.IDLE))
        teardown()
        val back = when {
            requiredVersion != null -> null
            storedActiveMatch() != null -> SessionPlace.MATCH
            store.lobby != null -> SessionPlace.LOBBY
            else -> null
        }
        setReconnecting(back)
        if (back != null) scheduleReturn()
    }

    // The connection died while a match or a waiting table of ours is still
    // stored (a deploy, a server blip, flaky wifi): keep trying to go back
    // every few seconds. The loop ends by itself — with the table restored, or
    // with the server's word that it is gone, which clears what is stored.
    private fun scheduleReturn() {
        callbacks.status("Connection lost — trying to rejoin…")
        retryJob?.cancel()
        retryJob = scope.launch {
            delay(REJOIN_RETRY_MS)
            if (live) return@launch
            val match = storedActiveMatch()
            val lobby = store.lobby
            if (match != null) {
                rejoinMatch(match.name, match.email)
            } else if (lobby != null) {
                returnToTable(store.playerName ?: NO_NAME, lobby.email, lobby.room)
            }
        }
    }

    // --- seat translation: server index <-> view index (0 = us at the bottom) ---

    private fun toView(serverIndex: Int): PlayerIndex = (serverIndex - myServerIndex + 4) % 4

    private fun toServer(viewIndex: Int): Int = (viewIndex + myServerIndex) % 4

    private fun seatPresentation(members: List<String>): GameAction.SeatNamesSet {
        val seatMembers = (0..3).map { view -> members.getOrNull(toServer(view)) ?: "" }
        return GameAction.SeatNamesSet(seatMembers, seatMembers.map { memberDisplayName(it, members, names) })
    }

    // --- session program ---

    private suspend fun program() = coroutineScope {
        if (pendingIntent != SessionIntent.STANDINGS) {
            callbacks.dispatch(GameAction.PhaseChanged(GamePhase.CONNECTING))
            callbacks.status("Connecting…")
        }

        val connected = connectPatiently()
        if (connected == null) {
            if (!silentStandings) callbacks.status(NO_ANSWER)
            goIdle()
            return@coroutineScope
        }
        socket = connected

        // Never wait for the answer: a server that predates client-hello
        // replies invalid-request, which decodes to Ignored.
        send(ClientCommand.ClientHello(CLIENT_PLATFORM, PROTOCOL_VERSION))
        sendName()
        send(ClientCommand.ConnectUser(email, "none", persistentPlayerKey()))
        // Standings reads straight from SQLite and does not need connect-user to finish first.
        if (pendingIntent != SessionIntent.STANDINGS) {
            delay(CONNECT_BEAT_MS)
        }

        // Frames that came in during the beat. Read here rather than after the
        // intent, so a refused client never creates a table it would abandon.
        val early = ArrayDeque<ServerEvent>()
        while (true) {
            val frame = connected.incoming.tryReceive()
            if (!frame.isSuccess) break
            decodeServerEvent(frame.getOrThrow())?.let { if (!arrived(it)) early.addLast(it) }
        }

        if (!live) return@coroutineScope // another device took over in the meantime

        // heartbeat — dies with this coroutine when the session ends, and stops once the match finishes
        val heartbeat = launch {
            while (callbacks.getModel().phase != GamePhase.FINISHED) {
                delay(PING_INTERVAL_MS)
                if (callbacks.getModel().phase == GamePhase.FINISHED) break
                if (inRoom) store.lobby?.let { store.lobby = it.copy(at = System.currentTimeMillis()) }
                send(ClientCommand.Ping)
            }
        }

        if (early.none { it is ServerEvent.UpdateRequired }) {
            issueIntent(pendingIntent, pendingJoinRoom)
        }

        // Frames are read as they come, apart from the loop below, which holds each event for the table's
        // pacing: see arrived.
        val events = Channel<ServerEvent>(Channel.UNLIMITED)
        val reader = launch {
            while (true) {
                val frame = connected.incoming.receiveCatching()
                if (frame.isClosed) {
                    events.trySend(ServerEvent.Disconnected)
                    break
                }
                decodeServerEvent(frame.getOrThrow())?.let { if (!arrived(it)) events.trySend(it) }
            }
        }

        try {
            while (true) {
                val event = early.removeFirstOrNull() ?: events.receive()
                if (handleEvent(event)) break
            }
        } finally {
            heartbeat.cancel()
            reader.cancel()
        }
    }

    // A few tries for someone who has just pressed a button. One for the quiet warm-up, and one on the way back to
    // a match or a table: scheduleReturn keeps at it, behind a screen that offers a way out. Read afresh after each
    // try, since the player can press something meanwhile. Null when we can't get through.
    private suspend fun connectPatiently(): GameSocket? {
        var tries = 1
        while (true) {
            try {
                leftSeat()?.takeIf { !it.told }?.let { sayWeLeft(it) }
                return socketFactory.connect(serverUrl)
            } catch (error: CancellationException) {
                throw error
            } catch (error: Exception) {
                callbacks.connectFailed(error.message ?: error.toString())
            }
            val returning = pendingIntent == SessionIntent.REJOIN || pendingIntent == SessionIntent.RETURN
            if (silentStandings || returning || tries++ >= CONNECT_TRIES) return null
            if (pendingIntent != SessionIntent.STANDINGS) callbacks.status("Still connecting…")
            delay(CONNECT_RETRY_MS)
        }
    }

    // A seat given up while offline is left before anything else, on a connection of its own: it may go by the
    // name we played under then.
    private suspend fun sayWeLeft(left: LeftSeat) {
        val socket = socketFactory.connect(serverUrl)
        try {
            socket.send(encodeCommand(ClientCommand.ClientHello(CLIENT_PLATFORM, PROTOCOL_VERSION)))
            socket.send(encodeCommand(ClientCommand.SetName(if (isRealName(displayName)) displayName else "")))
            socket.send(encodeCommand(ClientCommand.ConnectUser(left.email, "none", persistentPlayerKey())))
            when (answer(socket) { it == ServerEvent.UserConnected }) {
                is ServerEvent.ServerError -> { // it won't hear us as that player, however often we ask
                    store.left = null
                    return
                }
                is ServerEvent.UpdateRequired -> return // the connection that follows hears it too
                else -> {}
            }
            // a waiting table may have become a match since we last heard of it
            socket.send(encodeCommand(ClientCommand.LeaveGame(left.email)))
            answer(socket) { it == ServerEvent.LeaveAnswered }
            if (left.room != null) {
                socket.send(encodeCommand(ClientCommand.LeaveRoom(left.room, left.email)))
                answer(socket) { it == ServerEvent.RoomLeft }
            }
            store.left = left.copy(at = System.currentTimeMillis(), told = true)
        } finally {
            socket.close()
        }
    }

    // Waits for this answer, or a refusal, and drops whatever comes before it.
    private suspend fun answer(socket: GameSocket, wanted: (ServerEvent) -> Boolean): ServerEvent =
        withTimeoutOrNull(ANSWER_WAIT_MS) {
            while (true) {
                val frame = socket.incoming.receiveCatching().getOrNull() ?: break
                val event = decodeServerEvent(frame) ?: continue
                if (wanted(event) || event is ServerEvent.ServerError || event is ServerEvent.UpdateRequired) {
                    return@withTimeoutOrNull event
                }
            }
            null
        } ?: throw SocketError("the server didn't answer")

    // The server says that our old seat isn't free yet. Returns true when we've asked often enough.
    private suspend fun askAgainSoon(): Boolean {
        if (++leaveTries > LEAVE_TRIES) {
            searching = false
            goIdle()
            callbacks.status("Your last table is still finishing. Try again in a moment.")
            return true
        }
        callbacks.status("Leaving your last match…")
        val intent = pendingIntent
        val room = joinedRoomName
        delay(1_000)
        val calledOff = intent == SessionIntent.FIND_MATCH && !searching
        if (calledOff || pendingIntent != intent || joinedRoomName != room) return false
        // a bot taking our old seat takes it over whole, so say again who we are
        send(ClientCommand.ConnectUser(email, "none", persistentPlayerKey()))
        if (intent == SessionIntent.FIND_MATCH) {
            callbacks.status("")
            send(ClientCommand.FindMatch(email))
        } else {
            issueIntent(intent, room)
        }
        return false
    }

    private fun issueIntent(intent: SessionIntent, joinRoom: String?) {
        if (intent == SessionIntent.CREATE_ROOM) {
            createRoom()
        } else if (intent == SessionIntent.REJOIN) {
            callbacks.status("Rejoining your match…")
            send(ClientCommand.Rejoin(email))
        } else if (intent == SessionIntent.JOIN && joinRoom != null) {
            // an invite link: go straight to that table
            join(joinRoom)
        } else if (intent == SessionIntent.RETURN && joinRoom != null) {
            join(joinRoom)
            callbacks.status("Getting you back to your table…")
        } else if (intent == SessionIntent.STANDINGS) {
            callbacks.status("")
            requestStandings(standingsWindow)
        } else if (intent == SessionIntent.FIND_MATCH) {
            startSearch()
        }
    }

    // winner: the seat that takes the trick (the next leader), when known.
    private suspend fun finishTrickIfComplete(winner: PlayerIndex?) {
        if (cardsInTrick < 4) return
        val pacing = callbacks.getPacing()
        // Let people read the completed four-card tableau before announcing a
        // winner. The following wait keeps the queued next lead from drawing
        // over the winner highlight and collection sweep.
        delay(pacing.trickReadMs)
        callbacks.dispatch(GameAction.TrickEnded(winner, trickPoints))
        if (winner != null) pointsTaken[winner] += trickPoints
        cardsInTrick = 0
        trickPoints = 0
        delay(pacing.trickResolveMs)
    }

    private fun nameOf(member: String): String = memberDisplayName(member, callbacks.getModel().members, names)

    private fun askForVote(lost: String) {
        val name = nameOf(lost)
        myDeadline = null
        callbacks.status("$name abandoned the match.")
        callbacks.seatAbandoned(name)
    }

    // the hands our side has won, or null when the server doesn't know
    private fun ourHandsWon(handsWon: HandsWon?): Int? =
        if (myServerIndex % 2 == 0) handsWon?.evens else handsWon?.odds

    // Server events can arrive back-to-back, especially when bots answer
    // immediately. Present one event and hold the queue long enough for the
    // player to perceive it before the next event is rendered.
    private suspend fun presentThenPause(action: GameAction, durationMs: Long) {
        callbacks.dispatch(action)
        delay(durationMs)
    }

    // Returns true when the event loop is finished.
    private suspend fun handleEvent(event: ServerEvent): Boolean {
        val dispatch = callbacks::dispatch
        when (event) {
            is ServerEvent.TableName -> roomName = event.name

            ServerEvent.RoomCreated -> {
                waitingAt(roomName)
                myServerIndex = 0
                dispatch(GameAction.RoomEntered(roomName, listOf(email), isHost = true, target = tableTarget))
                callbacks.status("Your table is ready — fill the seats, then start.")
            }

            is ServerEvent.SearchStatus -> if (searching) {
                dispatch(GameAction.SearchUpdated(event.found, event.names, event.secondsLeft, event.members))
            }

            // ours was already answered on the spot; this covers a server that ends it
            ServerEvent.SearchCancelled -> {
                searchAsked = false
                if (searching) {
                    searching = false
                    dispatch(GameAction.SearchEnded)
                }
            }

            is ServerEvent.RoomMembers -> {
                // news of a table that still holds a seat for us, which we haven't asked to go back to
                if (!inRoom && joinedRoomName == null && !searchAsked) return false
                val away = event.away.orEmpty()
                myServerIndex = event.members.indexOf(email)
                if (inRoom) {
                    dispatch(GameAction.MembersChanged(event.members, event.target, event.seats, away))
                } else if (myServerIndex >= 0) {
                    // our join went through, or Play online found our group:
                    // this broadcast is our welcome, and the deal follows
                    // (a table we asked to join has its name; only Play online seats us unasked)
                    val online = joinedRoomName == null
                    val room = joinedRoomName ?: "Online match"
                    searching = false
                    searchAsked = false
                    waitingAt(room)
                    if (online) playing()
                    setReconnecting(null)
                    dispatch(
                        GameAction.RoomEntered(
                            room,
                            event.members,
                            // the host comes last, and may be back at their own table
                            isHost = !online && event.members.last() == email,
                            target = event.target,
                            online = online,
                        )
                    )
                    if (event.seats != null) dispatch(GameAction.MembersChanged(event.members, seats = event.seats, away = away))
                    callbacks.status("") // we're in, and only the host hears "game started" to replace it
                }
            }

            ServerEvent.GameStarted -> callbacks.status("Dealing…")

            ServerEvent.RoomLeft -> exitRoom("You left the table.")

            ServerEvent.RoomClosed -> if (inRoom) exitRoom("The host closed the table.")
            // answers checkTable's own connection, never this one
            is ServerEvent.RoomStatus -> {}

            ServerEvent.RemovedFromRoom -> if (inRoom) exitRoom("The host removed you from the table.")

            // the match we left may end only once we sit at the next table
            ServerEvent.GameAborted -> if (inRoom && !(leaveTries > 0 && callbacks.getModel().phase == GamePhase.LOBBY)) {
                exitRoom("A player disconnected — the game was abandoned.")
            }

            is ServerEvent.StartGameFailed -> {
                val away = event.away.orEmpty()
                saidAway = away
                callbacks.status(
                    when {
                        event.reason != "room-not-ready" -> "This game has already started."
                        away.isNotEmpty() -> startRefusedNote(away.map(::nameOf))
                        else -> "The table needs 4 players before the game can start."
                    }
                )
            }

            is ServerEvent.HandDealt -> {
                // mark the match rejoinable for a future launch
                playing()
                // A deal landing between hands starts the next hand of the match:
                // clear the per-hand session state before the model reset. Played
                // card ids recur across hands, so a stale locallyPlayed entry
                // would swallow a future broadcast.
                if (callbacks.getModel().phase == GamePhase.HAND_FINISHED) {
                    resetHandState()
                    val ours = actingHostEmail(callbacks.getModel().members) == email
                    dispatch(GameAction.HandReset)
                    if (ours && !askedNextHand) callbacks.dealtForUs()
                    askedNextHand = false
                }
                // First deal: seats are final now, pin everyone's display name.
                val model = callbacks.getModel()
                if (model.seatNames == null && model.members.size == 4) {
                    dispatch(seatPresentation(model.members))
                }
                // Hand N's first bidder sits at server seat (N-1) mod 4; the
                // dealer shuffles and deals from their left. Our cards are shown
                // once our packet has landed. A rejoin's snapshot never comes here.
                val hold = callbacks.presentDeal(
                    toView((callbacks.getModel().handNumber - 1) % 4),
                    callbacks.getModel().hand.isEmpty(),
                )
                if (hold > 0) delay(hold)
                dispatch(GameAction.HandDealt(event.cards))
                delay(callbacks.getPacing().dealCompleteMs)
            }

            is ServerEvent.Turn -> {
                // After a complete trick, the next leader is the trick's winner.
                finishTrickIfComplete(toView(event.playerIndex))
                dispatch(GameAction.ActivePlayerChanged(toView(event.playerIndex)))
            }

            is ServerEvent.BidRequested -> {
                dispatch(GameAction.PhaseChanged(GamePhase.BIDDING))
                dispatch(GameAction.RequestReceived(PendingRequest.Bid(event.minBid)))
            }

            is ServerEvent.BidPlaced -> presentThenPause(
                GameAction.BidPlaced(toView(event.playerIndex), event.bid),
                callbacks.getPacing().bidPauseMs,
            )

            is ServerEvent.BidResult -> {
                // The last to speak would stay lit as "bidding…" while the rest of the cards are dealt.
                dispatch(GameAction.ActivePlayerChanged(null))
                dispatch(GameAction.BidWon(toView(event.playerIndex), event.bid))
            }

            ServerEvent.ChooseTrumpRequested -> {
                // No turn comes with this, and the last bidder would stay lit as "bidding…".
                dispatch(GameAction.ActivePlayerChanged(0))
                dispatch(GameAction.RequestReceived(PendingRequest.Trump))
            }

            is ServerEvent.TrumpSelected -> dispatch(GameAction.TrumpSet(event.suit ?: chosenTrump, exposed = false))

            is ServerEvent.TrumpExposed -> dispatch(GameAction.TrumpRevealed(event.suit, toView(event.playerIndex)))

            is ServerEvent.CardPlayed -> {
                cardsInTrick++
                trickPoints += cardPoints(event.card)
                if (locallyPlayed.remove(event.card.id)) return false // already rendered
                if (toView(event.playerIndex) == 0 && locallyPlayed.isNotEmpty()) {
                    // ours was too late: the server had already picked another
                    correctTable("Time's up — another card was played for you")
                } else {
                    presentThenPause(
                        GameAction.CardPlayed(event.card, toView(event.playerIndex)),
                        callbacks.getPacing().cardPauseMs,
                    )
                }
            }

            is ServerEvent.PlayRequested -> {
                dispatch(GameAction.PhaseChanged(GamePhase.PLAYING))
                if (event.trumpSuit != null) {
                    dispatch(GameAction.TrumpSet(event.trumpSuit, exposed = true))
                }
                val mustTrump = justExposed
                justExposed = false
                dispatch(
                    GameAction.RequestReceived(PendingRequest.Play(event.firstSuit, event.trumpSuit, mustTrump))
                )
                // The cards before this turn took a while to land: our time starts from now that it shows.
                send(ClientCommand.TurnSeen(email))
            }

            is ServerEvent.PointsWon -> {
                val points = (0..3).map { view -> event.points[toServer(view)] ?: 0 }
                // No turn broadcast follows the last trick — derive its winner from
                // the gap between the final totals and what we attributed so far.
                val lastWinner =
                    if (trickPoints > 0) (0..3).firstOrNull { view -> points[view] - pointsTaken[view] == trickPoints }
                    else null
                finishTrickIfComplete(lastWinner)
                // only the hand is over — hand-result (and possibly match-over)
                // follow on the same socket, so the loop keeps running
                dispatch(GameAction.HandFinished(points))
            }

            is ServerEvent.HandResult -> {
                // evens is the team of even *server* seats; ours iff we sit even
                val usEvens = myServerIndex % 2 == 0
                dispatch(
                    GameAction.HandResult(
                        bidder = toView(event.bidder),
                        bid = event.bid,
                        made = event.made,
                        us = if (usEvens) event.evens else event.odds,
                        them = if (usEvens) event.odds else event.evens,
                        target = event.target,
                        handsWon = ourHandsWon(event.handsWon),
                    )
                )
            }

            is ServerEvent.MatchOver -> {
                store.activeMatch = null
                inRoom = false
                joinedRoomName = null
                val usEvens = myServerIndex % 2 == 0
                dispatch(
                    GameAction.MatchOver(
                        winner = if ((event.winner == Team.EVENS) == usEvens) MatchSide.US else MatchSide.THEM,
                        us = if (usEvens) event.evens else event.odds,
                        them = if (usEvens) event.odds else event.evens,
                        hands = event.hands,
                        handsWon = ourHandsWon(event.handsWon),
                    )
                )
                // Keep reading so post-match Standings and inline name claims receive their reply.
                return false
            }

            is ServerEvent.PlayerDisconnected ->
                if (event.email in saidAway) {
                    saidAway = saidAway - event.email
                } else if (event.email != email) { // our own drop notice can only reach us after we reconnected
                    val name = nameOf(event.email)
                    callbacks.status(
                        if (callbacks.getModel().phase == GamePhase.LOBBY) {
                            "$name is away. Their seat is kept for ${timeWords(event.graceSeconds)}."
                        } else {
                            "$name lost connection — holding their seat up to ${event.graceSeconds}s…"
                        }
                    )
                }

            is ServerEvent.PlayerReconnected -> {
                saidAway = emptyList()
                if (event.email != email) callbacks.status("${nameOf(event.email)} is back.")
            }

            // Never queued: see arrived.
            ServerEvent.SessionReplaced, is ServerEvent.EmotePlayed, is ServerEvent.TurnTimer,
            is ServerEvent.NameSet, is ServerEvent.PlayerNames -> {}

            is ServerEvent.TimedOut -> {
                val seat = toView(event.seat)
                if (seat == 0) {
                    // the server's pick for us follows; whatever we were about to answer is off
                    myDeadline = null
                    callbacks.dispatch(GameAction.RequestCleared)
                }
                callbacks.timedOut(seat)
            }

            is ServerEvent.SeatAbandoned -> askForVote(event.email)

            is ServerEvent.SeatReplaced -> {
                // the seat's new identity reaches everyone: refresh members and
                // the pinned seat names, then carry on playing
                val model = callbacks.getModel()
                dispatch(GameAction.MembersChanged(event.members))
                if (model.seatNames != null) dispatch(seatPresentation(event.members))
                // a person in the seat is its own player, back in time: the vote is off
                val name = memberDisplayName(event.email, event.members, names)
                callbacks.status(if (isBotMember(event.email)) "$name takes over the seat." else "$name is back.")
                callbacks.seatResolved()
            }

            is ServerEvent.Standings -> callbacks.standings(event.standings)

            is ServerEvent.NoRunningGame -> {
                // asked about a card just as the match ended: its result is up, and stays
                if (callbacks.getModel().phase == GamePhase.FINISHED) return false
                // the match we tried to rejoin is gone — back to a fresh start
                store.activeMatch = null
                callbacks.status(
                    if (event.replaced) "You were away too long, so a bot took your seat in that match."
                    else "That match has ended."
                )
                goIdle()
                return true
            }

            is ServerEvent.GameSnapshot -> {
                val correction = correcting
                correcting = null
                restoreSnapshot(event.snapshot, correction)
                setReconnecting(null)
                callbacks.status(if (correction != null) "" else "Reconnected — back at the table.")
                // before the panels it counts down on
                event.snapshot.nextHandIn?.let { startTurnClock(0, it) }
                // between hands, the verdict panel comes back up
                val lastResult = event.snapshot.lastResult
                if (lastResult != null && event.snapshot.stage == SnapshotStage.BETWEEN_HANDS) {
                    handleEvent(lastResult)
                }
                // and if the server was waiting on us, the original request re-arms
                // the bid/trump/play UI exactly as if it had just arrived
                event.snapshot.request?.let { handleEvent(it) }
                myDeadline = null
                val awaiting = event.snapshot.awaiting
                val left = event.snapshot.turnEndsIn
                if (awaiting != null && left != null) startTurnClock(awaiting, left)
                event.snapshot.vote?.let { askForVote(it.email) }
                if (correction != null) callbacks.cardReturned(correction.reason)
            }

            is ServerEvent.ServerError -> return handleServerError(event.message)

            ServerEvent.Disconnected -> {
                if (callbacks.getModel().phase == GamePhase.FINISHED) {
                    teardown()
                    return true
                }
                if (!silentStandings && (inRoom || searching || pendingIntent != SessionIntent.STANDINGS)) {
                    callbacks.status("Disconnected from the game server.")
                }
                goIdle()
                return true
            }

            is ServerEvent.UpdateRequired -> {
                requiredVersion = event.minVersion
                retryJob?.cancel()
                callbacks.updateRequired(event.minVersion)
                goIdle()
                return true
            }

            // The start screen lists no tables now (an invite link names its table), and the standings took the
            // leaderboard's place.
            is ServerEvent.ActiveRooms, is ServerEvent.Leaderboard, is ServerEvent.ProtocolOk, ServerEvent.RoomJoined, ServerEvent.UserConnected,
            ServerEvent.LeaveAnswered, is PlayerEvent, is ServerEvent.Ignored -> {}
        }
        return false
    }

    private fun restoreSnapshot(s: MatchSnapshot, correction: Correction?) {
        inRoom = true
        myServerIndex = s.yourSeat
        cardsInTrick = s.trick.size
        trickPoints = s.trick.sumOf { cardPoints(it.card) }
        pointsTaken = (0..3).map { view -> s.points[toServer(view)] ?: 0 }.toMutableList()
        locallyPlayed.clear()
        chosenTrump = null
        justExposed = correction?.mustTrump ?: false
        askedNextHand = false
        playing()

        val phase = when (s.stage) {
            SnapshotStage.BETWEEN_HANDS -> GamePhase.HAND_FINISHED
            SnapshotStage.CHOOSING_TRUMP -> GamePhase.CHOOSING_TRUMP
            SnapshotStage.PLAYING -> GamePhase.PLAYING
            SnapshotStage.BIDDING -> GamePhase.BIDDING
        }
        val seats = seatPresentation(s.members)
        val tricksByView = (0..3).map { view -> s.tricks[toServer(view)] ?: 0 }
        val usEvens = s.yourSeat % 2 == 0
        callbacks.dispatch(
            GameAction.SnapshotRestored(
                initialGameModel.copy(
                    phase = phase,
                    names = names,
                    roomName = s.room,
                    members = s.members,
                    // the host created the room first, so they sit at the end of
                    // the server's newest-first member list
                    isHost = s.members.lastOrNull() == email,
                    seatMembers = seats.members,
                    seatNames = seats.names,
                    hand = s.yourHand,
                    playedCards = s.trick.map { PlayedCardModel(it.card, toView(it.seat)) },
                    activePlayer = s.awaiting?.let { toView(it) },
                    score = pointsTaken[0] + pointsTaken[2],
                    tricks = tricksByView[0] + tricksByView[2],
                    theirScore = pointsTaken[1] + pointsTaken[3],
                    theirTricks = tricksByView[1] + tricksByView[3],
                    currentBid = s.bidResult?.value ?: s.highBid?.value ?: 16,
                    bidsPlaced = if (s.bidResult != null || s.highBid != null) 1 else 0,
                    highBidder = s.highBid?.let { toView(it.seat) },
                    bidWinner = s.bidResult?.let { toView(it.seat) },
                    finalBid = s.bidResult?.value,
                    trumpSuit = s.trumpSuit,
                    trumpExposed = s.trumpExposed,
                    matchUs = if (usEvens) s.evens else s.odds,
                    matchThem = if (usEvens) s.odds else s.evens,
                    matchTarget = s.target,
                    handNumber = s.handNumber,
                    handsWon = ourHandsWon(s.handsWon),
                ),
                correction = correction != null,
            )
        )
    }

    private suspend fun handleServerError(message: String): Boolean {
        val friendly = linkedMapOf(
            "already-in-match" to "You're still in a match — taking you back to it…",
            "user-not-connected" to "The server lost track of you. Try again in a moment.",
            "wrong-player-key" to "This device couldn't be matched to your player, so you'll start as a new one. Try again.",
            "too-many-players" to "Too many new players from your network just now. Try again in a few minutes.",
            "no-such-room" to "That table is no longer open.",
            "room-full" to "That table is already full.",
            "must-open-bid" to "You open the bidding — pick a bid of 16 or more.",
            "invalid-bid" to "That bid is no longer high enough.",
            "invalid-card" to "You must follow suit while you can.",
            "must-play-trump" to "You called for the trump, so you must play one.",
            "invalid-expose" to "You can only call for the trump when you cannot follow suit.",
        )
        // our match is there but not up yet, and the server hangs up next: the way back asks again
        if (message.contains("match-not-ready")) return false
        val match = friendly.keys.firstOrNull { message.contains(it) }
        // a match we have just left can hold us a moment longer
        val sitting = pendingIntent != SessionIntent.REJOIN && pendingIntent != SessionIntent.STANDINGS
        if ((match == "already-in-match" || match == "user-not-connected") && !inRoom && sitting && leftSeat() != null) {
            return askAgainSoon()
        }
        callbacks.status(if (match != null) friendly.getValue(match) else "Server rejected that: $message")
        // the server refused to seat us elsewhere while our match still
        // runs — go claim that seat instead of arguing
        if (match == "already-in-match") {
            searching = false
            searchAsked = false
            pendingIntent = SessionIntent.REJOIN
            send(ClientCommand.Rejoin(email))
            return false
        }
        // the card we have already laid on the table isn't there: back to what the server has
        if ((match == "invalid-card" || match == "must-play-trump") && locallyPlayed.isNotEmpty()) {
            correctTable(friendly.getValue(match), mustTrump = match == "must-play-trump")
            return false
        }
        // the server knows our ID by another key, so we can't play as it any more: the next session makes a new one
        if (match == "wrong-player-key") {
            store.playerId = null
            store.activeMatch = null
            store.lobby = null
            store.left = null
            goIdle()
            return true
        }
        if (match == "too-many-players") {
            goIdle()
            return true
        }
        // a second find-match while the first still stands: we are searching already
        if (message.contains("already-searching")) {
            callbacks.status("")
            return false
        }
        // a search the server refused leaves us at the start screen, with its reason up
        if (match == "user-not-connected" && searching) {
            searching = false
            callbacks.dispatch(GameAction.SearchEnded)
            return false
        }
        // a failed entry (vanished or full table — e.g. a stale invite
        // link) must hand back a working start screen, not a bare felt
        if (!inRoom && (match == "no-such-room" || match == "room-full")) {
            val refused = joinedRoomName
            store.lobby = null
            val ownTable = pendingIntent == SessionIntent.RETURN && refused?.contains("#${persistentTableTag()}") == true
            if (ownTable) callbacks.status("Your table closed while you were away. Open a new one to play.")
            goIdle()
            if (refused != null && !ownTable) callbacks.joinRefused(refused)
            return true
        }
        return false
    }
}
