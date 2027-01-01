package dev.synth.core

import kotlin.math.roundToInt
import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.ExperimentalCoroutinesApi
import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.channels.ReceiveChannel
import kotlinx.coroutines.test.TestScope
import kotlinx.coroutines.test.advanceTimeBy
import kotlinx.coroutines.test.runCurrent
import kotlinx.coroutines.test.runTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNull
import kotlin.test.assertTrue

// No TS counterpart: on the web this path is covered by the Playwright suites.
// Everything runs on virtual time against a fake socket.

private class FakeSocket : GameSocket {
    private val frames = Channel<String>(Channel.UNLIMITED)
    val sent = mutableListOf<String>()
    var closed = false

    override val incoming: ReceiveChannel<String> get() = frames
    override val isOpen: Boolean get() = !closed

    override fun send(text: String) {
        if (!closed) sent.add(text)
    }

    override fun close() {
        closed = true
    }

    override fun drop() {
        closed = true
        frames.close()
    }

    fun receive(vararg wire: String) = wire.forEach { frames.trySend(it) }
}

private class FakeStore : SessionStore {
    override var playerId: String? = null
    override var playerKey: String? = null
    override var tableTag: String? = null
    override var playerName: String? = null
    override var activeMatch: String? = null
    override var lobby: StoredLobby? = null
    override var left: LeftSeat? = null
}

private class Harness(scope: CoroutineScope, val store: FakeStore = FakeStore()) : SessionCallbacks {
    override fun presentDeal(firstBidder: PlayerIndex, firstPacket: Boolean): Long {
        dealsPresented.add(firstBidder to firstPacket)
        return dealHold
    }

    val sockets = mutableListOf<FakeSocket>()
    val connectUrls = mutableListOf<String>()
    var failConnects = 0
    var connectGate: CompletableDeferred<Unit>? = null

    var state = initialGameModel
    val actions = mutableListOf<GameAction>()
    val statuses = mutableListOf<String>()
    val emotes = mutableListOf<Pair<Int, String>>()
    val abandoned = mutableListOf<String>()
    var resolved = 0
    val standingsList = mutableListOf<StandingsData>()
    val reconnectStates = mutableListOf<SessionPlace?>()
    val updates = mutableListOf<Int>()
    val turnClocks = mutableListOf<Pair<PlayerIndex, Int>>()
    val dealClocks = mutableListOf<Int>()
    val timeouts = mutableListOf<PlayerIndex>()
    var dealtForUs = 0
    val replacedAt = mutableListOf<SessionPlace>()
    val refusals = mutableListOf<String>()
    val connectFailures = mutableListOf<String>()
    val cardsReturned = mutableListOf<String>()
    val profile = gamePacing()
    val dealsPresented = mutableListOf<Pair<Int, Boolean>>()
    var dealHold = 0L

    val session = GameSession(
        callbacks = this,
        socketFactory = { url ->
            connectUrls.add(url)
            connectGate?.await()
            if (failConnects > 0) {
                failConnects--
                throw SocketError("could not connect to $url")
            }
            FakeSocket().also { sockets.add(it) }
        },
        store = store,
        serverUrl = "ws://test",
        scope = scope,
        newPlayerId = { "abc123" },
        newPlayerKey = { "key1" },
        newTableTag = { "t4g" },
    )

    val socket get() = sockets.last()

    fun legalCards() = state.hand.filter { isLegalPlay(state, it) }.map { it.id }
    fun play(cardId: String) = session.playCard(state.hand.first { it.id == cardId })

    override fun dispatch(action: GameAction) {
        actions.add(action)
        state = gameReducer(state, action)
    }

    override fun getModel() = state
    override fun getPacing() = profile
    override fun status(text: String) { statuses.add(text) }
    override fun emote(seat: PlayerIndex, emote: String) { emotes.add(seat to emote) }
    override fun seatAbandoned(name: String) { abandoned.add(name) }
    override fun seatResolved() { resolved++ }
    override fun standings(data: StandingsData) { standingsList.add(data) }
    override fun reconnecting(to: SessionPlace?) { reconnectStates.add(to) }
    override fun turnTimer(seat: PlayerIndex, deadline: Long) { turnClocks.add(seat to secondsTo(deadline)) }
    override fun dealTimer(deadline: Long) { dealClocks.add(secondsTo(deadline)) }
    override fun timedOut(seat: PlayerIndex) { timeouts.add(seat) }
    override fun dealtForUs() { dealtForUs++ }
    override fun replaced(place: SessionPlace) { replacedAt.add(place) }
    override fun cardReturned(reason: String) { cardsReturned.add(reason) }
    override fun connectFailed(reason: String) { connectFailures.add(reason) }
    override fun joinRefused(roomName: String) { refusals.add(roomName) }
    val playerEvents = mutableListOf<PlayerEvent>()
    var connections = 0
    var offlines = 0
    override fun players(event: PlayerEvent) { playerEvents.add(event) }
    override fun connected() { connections++ }
    override fun offline() { offlines++ }

    private fun secondsTo(deadline: Long) = ((deadline - System.currentTimeMillis()) / 1000.0).roundToInt()
    override fun updateRequired(minVersion: Int) { updates.add(minVersion) }
}

private const val ME = "asha-abc123@game.local"
// after a game: only our name is left, which belongs to the connection
private val cleared = initialGameModel.copy(names = mapOf(ME to "Asha"))
private const val HELLO = "(client-hello \"android\" 3)"
private const val CONNECT = "(connect-user \"$ME\" \"none\" \"key1\")"
private const val NAME = "(set-name \"Asha\")"
private const val FIND = "(find-match \"$ME\")"
private const val JACK = "#s(card jack 7 club 3)"
private const val SEVEN = "#s(card seven 0 heart 0)"
private const val OUR_TURN = "play-card (cards-played) (game-state (trump-suit . #f) (first-suit . #f))"
private const val MIN_DEAL = "(hand \"$ME\" (#s(card jack 7 club 3) #s(card seven 0 heart 0)))"

@OptIn(ExperimentalCoroutinesApi::class)
class GameSessionTest {
    private fun TestScope.harness() = Harness(backgroundScope)

    private fun TestScope.settle(ms: Long = 0) {
        if (ms > 0) advanceTimeBy(ms)
        runCurrent()
    }

    // A human at server seat 2 of a running match, hand dealt and paced through.
    private fun TestScope.seatedAtTwo(h: Harness) {
        h.session.joinByLink("Asha", "their table")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(room-members \"their table\" (\"g@x\" bot-1 \"$ME\" \"host@x\"))", "(game-started)", MIN_DEAL)
        settle()
        settle(h.profile.dealCompleteMs)
    }

    // --- who is here ---

    @Test
    fun `asks about players only once the server knows us`() = runTest {
        val h = harness()
        assertFalse(h.session.sendAboutPlayers(PlayerCommand.GetPlayers))
        h.session.warmStandings("Asha")
        settle()
        assertFalse(h.session.sendAboutPlayers(PlayerCommand.GetPlayers))
        h.socket.receive("user-connected", "(players-online 2)")
        settle()
        assertEquals(1, h.connections)
        assertEquals(listOf<PlayerEvent>(PlayerEvent.PlayersOnline(2)), h.playerEvents)
        assertTrue(h.session.sendAboutPlayers(PlayerCommand.WatchPlayers(true)))
        assertEquals("(watch-players #t)", h.socket.sent.last())
        h.socket.drop()
        settle()
        assertEquals(1, h.offlines)
        assertFalse(h.session.sendAboutPlayers(PlayerCommand.GetPlayers))
        assertEquals(emptyList(), h.statuses.filter { it.isNotEmpty() })
    }

    @Test
    fun `gets up from its own table to sit down at another`() = runTest {
        val h = harness()
        h.session.createTable("Asha", 2)
        settle(CONNECT_BEAT_MS)
        h.socket.receive("user-connected", "room-created")
        settle()
        h.session.standUp()
        h.session.joinByLink("Asha", "Rohan's table #x1")
        settle()
        assertEquals("(join-room \"Rohan's table #x1\" \"$ME\")", h.socket.sent.last())
        h.socket.receive("(room-members \"Rohan's table #x1\" (\"$ME\" \"rohan@x\"))")
        settle()
        assertEquals("Rohan's table #x1", h.state.roomName)
        assertEquals("Rohan's table #x1", h.store.lobby?.room)
    }

    // --- the dealer's shuffle ---

    @Test
    fun `holds a live deal back while the dealer shuffles and deals`() = runTest {
        val h = harness()
        h.dealHold = 2_100
        h.session.joinByLink("Asha", "their table")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(room-members \"their table\" (\"g@x\" bot-1 \"$ME\" \"host@x\"))", "(game-started)", MIN_DEAL)
        settle()
        // hand 1 opens at server seat 0, which is two seats on from us at seat 2
        assertEquals(listOf(2 to true), h.dealsPresented)
        assertTrue(h.actions.none { it is GameAction.HandDealt })
        settle(2_099)
        assertTrue(h.actions.none { it is GameAction.HandDealt })
        settle(1)
        assertTrue(h.actions.any { it is GameAction.HandDealt })
        settle(h.profile.dealCompleteMs)
        // the second packet only sends the packets round
        h.socket.receive(MIN_DEAL)
        settle()
        assertEquals(2 to false, h.dealsPresented.last())
    }

    // --- client-hello ---

    @Test
    fun `says hello first and does not wait for an answer`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle()
        assertEquals(listOf(HELLO, NAME, CONNECT), h.socket.sent)
        // the beat passes with no reply at all, as with an old server
        settle(CONNECT_BEAT_MS)
        assertEquals(listOf(HELLO, NAME, CONNECT, FIND), h.socket.sent)
    }

    @Test
    fun `an old server's invalid-request reply changes nothing`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("invalid-request", "#<void>", "room-created")
        settle()
        assertEquals(GamePhase.LOBBY, h.state.phase)
        assertEquals(emptyList(), h.updates)
    }

    @Test
    fun `protocol-ok is a quiet no-op`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle()
        val before = h.actions.toList()
        h.socket.receive("(protocol-ok 1)", "(name-set \"Asha\")")
        settle(CONNECT_BEAT_MS)
        assertEquals(before, h.actions)
        assertEquals(listOf(HELLO, NAME, CONNECT, "(make-room \"$ME\" \"Asha's table #t4g\" 6)"), h.socket.sent)
    }

    // --- identity ---

    @Test
    fun `builds and stores the same identity as the web`() = runTest {
        val h = harness()
        h.session.createTable("  Asha B!  ", target = 2)
        settle()
        assertEquals("asha-b-abc123@game.local", h.session.email)
        assertEquals("Asha B!", h.session.displayName)
        assertEquals("Asha B!'s table #t4g", h.session.roomName)
        assertEquals(2, h.session.tableTarget)
        assertEquals("abc123", h.store.playerId)
        assertEquals("t4g", h.store.tableTag)
        assertEquals("Asha B!", h.store.playerName)
    }

    @Test
    fun `an existing player id is kept and an empty name falls back`() = runTest {
        val h = harness()
        h.store.playerId = "zzz999"
        h.session.findMatch("   ")
        settle()
        assertEquals("player-zzz999@game.local", h.session.email)
        assertEquals("Player", h.session.displayName)
    }

    @Test
    fun `the player key is made once and sent with every connection`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle()
        assertEquals("key1", h.store.playerKey)
        assertTrue(CONNECT in h.socket.sent)

        val later = harness()
        later.store.playerId = "abc123"
        later.store.playerKey = "saved-before"
        later.session.createTable("Asha")
        settle()
        assertTrue("(connect-user \"$ME\" \"none\" \"saved-before\")" in later.socket.sent)
    }

    @Test
    fun `a table keeps its tag, so an old invite still finds it`() = runTest {
        val h = harness()
        h.store.tableTag = "kept"
        h.session.createTable("Asha")
        settle()
        assertEquals("Asha's table #kept", h.session.roomName)
    }

    @Test
    fun `a server that takes no more new players sends us back to the start screen`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error too-many-players)")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals("abc123", h.store.playerId)
    }

    @Test
    fun `an ID the server knows by another key is given up for a new one`() = runTest {
        val h = harness()
        h.store.playerId = "taken1"
        h.store.playerKey = "mine"
        h.store.activeMatch = "asha-taken1@game.local"
        h.session.rejoinMatch("Asha", "asha-taken1@game.local")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error wrong-player-key)")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertNull(h.store.activeMatch)
        assertTrue(h.socket.closed)

        // the next try is a new player, and not a retry of the refused seat
        settle(REJOIN_RETRY_MS * 2)
        assertEquals(1, h.sockets.size)
        h.session.createTable("Asha")
        settle()
        assertEquals(ME, h.session.email)
        assertEquals("mine", h.store.playerKey)
    }

    // --- lobby to deal ---

    @Test
    fun `lobby to deal`() = runTest {
        val h = harness()
        h.session.createTable("Asha", target = 2)
        settle()
        h.socket.receive("(name-set \"Asha\")")
        settle(CONNECT_BEAT_MS)
        assertEquals("(make-room \"$ME\" \"Asha's table #t4g\" 2)", h.socket.sent.last())

        h.socket.receive("room-created")
        settle()
        assertEquals(GamePhase.LOBBY, h.state.phase)
        assertTrue(h.state.isHost)
        assertEquals(2, h.state.matchTarget)
        assertEquals("Your table is ready — fill the seats, then start.", h.statuses.last())

        h.session.addBot()
        assertEquals("(add-bot-to-room \"Asha's table #t4g\")", h.socket.sent.last())

        // not enough players yet: the start guard holds
        val sentBefore = h.socket.sent.size
        h.session.startGame()
        assertEquals(sentBefore, h.socket.sent.size)

        h.socket.receive("(room-members \"Asha's table #t4g\" (bot-3 bot-2 bot-1 \"$ME\") 2)")
        settle()
        assertEquals(listOf("bot-3", "bot-2", "bot-1", ME), h.state.members)

        // a full table: no more bots, and it can start
        h.session.addBot()
        assertEquals(sentBefore, h.socket.sent.size)
        h.session.startGame()
        assertEquals("(start-game \"Asha's table #t4g\")", h.socket.sent.last())

        h.socket.receive("(game-started)", MIN_DEAL, "(request-bid 16)")
        settle()
        assertEquals(GamePhase.BIDDING, h.state.phase)
        assertEquals(listOf("clubs-J", "hearts-7"), h.state.hand.map { it.id })
        assertEquals(ME, h.store.activeMatch)
        // seat 3 of the server is us, so view 1 is server seat 0
        assertEquals(listOf(ME, "bot-3", "bot-2", "bot-1"), h.state.seatMembers)
        assertEquals(listOf("Asha", "Tara", "Arjun", "Mira"), h.state.seatNames)
        // the bid request waits for the deal to settle
        assertNull(h.state.pendingRequest)
        settle(h.profile.dealCompleteMs)
        runCurrent()
        assertEquals(PendingRequest.Bid(16), h.state.pendingRequest)

        h.session.bid(17)
        assertEquals("(put-bid \"$ME\" 17)", h.socket.sent.last())
        assertNull(h.state.pendingRequest)
    }

    @Test
    fun `standings then join on the same connection`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        // a table list, should a server still send one, changes nothing
        val before = h.actions.toList()
        h.socket.receive("(active-rooms (((host . \"h@x\") (name . \"t\") (members \"h@x\"))))")
        settle()
        assertEquals(before, h.actions)

        h.session.joinByLink("Asha", "t")
        assertEquals("(join-room \"t\" \"$ME\")", h.socket.sent.last())
        h.socket.receive("(room-members \"t\" (\"$ME\" \"h@x\") 2)")
        settle()
        assertEquals(1, h.sockets.size)
        assertEquals("t", h.state.roomName)
        assertFalse(h.state.isHost)
        assertEquals(2, h.state.matchTarget)

        h.session.leaveRoom()
        assertEquals("(leave-room \"t\" \"$ME\")", h.socket.sent.last())
        h.socket.receive("room-left")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals("You left the table.", h.statuses.last())
        assertEquals("(leave-room \"t\" \"$ME\")", h.socket.sent.last())
        assertFalse(h.state.online)
    }

    // --- Play online ---

    @Test
    fun `play online searches, counts down and is seated with no lobby`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        assertEquals(FIND, h.socket.sent.last())
        assertEquals(GamePhase.SEARCHING, h.state.phase)
        assertEquals(SearchState(1, emptyList(), null), h.state.search)

        h.socket.receive("searching", "(search-status ((found . 1) (names \"Asha\") (seconds-left . 5)))")
        settle()
        assertEquals(SearchState(1, listOf("Asha"), 5), h.state.search)
        h.socket.receive("(search-status ((found . 2) (names \"Asha\" \"Birju\") (seconds-left . 15)))")
        settle()
        assertEquals(SearchState(2, listOf("Asha", "Birju"), 15), h.state.search)

        h.session.playBotsNow()
        assertEquals("(play-bots-now \"$ME\")", h.socket.sent.last())
        h.socket.receive("match-starting", "(room-members \"online-1\" (bot-2 \"b@x\" bot-1 \"$ME\") 2)", "(game-started)", MIN_DEAL)
        settle()
        assertTrue(h.state.online)
        assertNull(h.state.search)
        assertEquals("Online match", h.state.roomName)
        assertEquals(GamePhase.BIDDING, h.state.phase)
        assertEquals(2, h.state.matchTarget)
        assertEquals(ME, h.store.activeMatch)
        // partners sit across: the other human is at view 2
        assertEquals("b@x", h.state.seatMembers?.get(2))

        // a late status after we were seated changes nothing
        h.socket.receive("(search-status ((found . 2) (names) (seconds-left . 3)))")
        settle()
        assertNull(h.state.search)
    }

    @Test
    fun `cancel goes back to the start screen at once`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.cancelSearch()
        assertEquals("(cancel-search \"$ME\")", h.socket.sent.last())
        assertEquals(cleared, h.state)
        // bots-now and a second cancel go nowhere once we stopped
        val sent = h.socket.sent.size
        h.session.playBotsNow()
        h.session.cancelSearch()
        assertEquals(sent, h.socket.sent.size)
        h.socket.receive("search-cancelled", "(search-status ((found . 1) (names) (seconds-left . 4)))")
        settle()
        assertEquals(cleared, h.state)

        // and the same connection searches again
        h.session.findMatch("Asha")
        assertEquals(1, h.sockets.size)
        assertEquals(FIND, h.socket.sent.last())
        assertEquals(GamePhase.SEARCHING, h.state.phase)
    }

    @Test
    fun `cancelling a search that waited for the last match leaves no note behind`() = runTest {
        val h = leftOffline { seatedAtTwo(it) }
        h.session.findMatch("Asha")
        settle()
        h.socket.receive("user-reconnected", "(leaving)")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error already-in-match)")
        settle()
        assertEquals("Leaving your last match…", h.statuses.last())
        h.session.cancelSearch()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals("", h.statuses.last())
    }

    @Test
    fun `a server-ended search returns to the start screen`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("search-cancelled")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
    }

    @Test
    fun `already-in-match while searching rejoins the match`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error already-in-match)")
        settle()
        assertEquals("(rejoin \"$ME\")", h.socket.sent.last())
        assertEquals("You're still in a match — taking you back to it…", h.statuses.last())
        // bots-now is no longer ours to press
        h.session.playBotsNow()
        assertEquals("(rejoin \"$ME\")", h.socket.sent.last())
    }

    @Test
    fun `already-searching is quiet and user-not-connected ends the search`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error already-searching)")
        settle()
        assertEquals("", h.statuses.last())
        assertEquals(GamePhase.SEARCHING, h.state.phase)

        h.socket.receive("(error user-not-connected)")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals("The server lost track of you. Try again in a moment.", h.statuses.last())
    }

    @Test
    fun `a renamed player searches on the same connection`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.findMatch("Birju")
        settle(CONNECT_BEAT_MS)
        assertEquals(1, h.sockets.size)
        assertEquals("Birju", h.session.displayName)
        assertEquals(listOf("(set-name \"Birju\")", FIND), h.socket.sent.takeLast(2))
    }

    @Test
    fun `joining stops saying so once we are in`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)

        h.session.join("t")
        assertEquals("Joining the table…", h.statuses.last())
        h.socket.receive("(room-members \"t\" (\"$ME\" \"h@x\") 2)")
        settle()
        assertEquals("", h.statuses.last())
    }

    @Test
    fun `choosing trump takes the turn off the last bidder`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(turn 1)")
        settle()
        assertEquals(3, h.state.activePlayer)

        h.socket.receive("(choose-trump)")
        settle()
        assertEquals(0, h.state.activePlayer)
        assertEquals(PendingRequest.Trump, h.state.pendingRequest)
    }

    @Test
    fun `the end of the auction lights nobody`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(turn 1)", "(bid-placed 1 pass)")
        settle(h.profile.bidPauseMs)
        assertEquals(3, h.state.activePlayer)

        h.socket.receive("(bid-result (17 . 0))")
        settle()
        assertEquals(17, h.state.finalBid)
        assertNull(h.state.activePlayer)
    }

    @Test
    fun `standings ask over a live session or connect for it`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        assertEquals("(get-standings \"$ME\" week)", h.socket.sent.last())
        h.socket.receive(
            "(standings ((window . week) (you (rank . 1) (name . \"Asha\") (named . #t) (points . 20) (played . 1) (won . 1) (hands-played . 6) (hands-won . 5)) (rows ((rank . 1) (name . \"Asha\") (points . 20) (played . 1) (won . 1) (hands-won . 5) (is-you . #t)))))"
        )
        settle()
        assertEquals(20, h.standingsList.last().you.points)
        assertEquals(StandingsWindow.WEEK, h.standingsList.last().window)
        h.session.showStandings("Asha", StandingsWindow.ALL)
        assertEquals(1, h.sockets.size)
        assertEquals("(get-standings \"$ME\" all)", h.socket.sent.last())
        // renaming on the home screen says so on the same connection
        h.session.showStandings("Kabir", StandingsWindow.WEEK)
        settle(CONNECT_BEAT_MS)
        assertEquals(1, h.sockets.size)
        assertEquals(listOf("(set-name \"Kabir\")", "(get-standings \"$ME\" week)"), h.socket.sent.takeLast(2))
        // claiming a name over an active socket persists it and registers it with the server
        h.session.claimName("Meera")
        assertEquals("Meera", h.store.playerName)
        assertEquals(listOf("(set-name \"Meera\")", "(get-standings \"$ME\" week)"), h.socket.sent.takeLast(2))
    }

    @Test
    fun `warm standings stays idle and skips the connect beat`() = runTest {
        val h = harness()
        h.session.warmStandings("Asha")
        runCurrent()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals("(get-standings \"$ME\" week)", h.socket.sent.last())
    }

    @Test
    fun `a name typed after connecting reaches the server before they play`() = runTest {
        val h = harness()
        h.session.warmStandings("")
        settle()
        h.socket.receive("user-connected")
        settle()
        h.session.warmStandings("Asha")
        h.session.warmStandings("Asha")
        settle()
        assertEquals(1, h.connections)
        assertEquals(listOf("(set-name \"Asha\")"), h.socket.sent.filter { it.startsWith("(set-name \"Asha") })
    }

    @Test
    fun `standings tap does not lose a play-online tap while connecting`() = runTest {
        val gate = CompletableDeferred<Unit>()
        val h = harness()
        h.connectGate = gate
        h.session.warmStandings("Asha")
        runCurrent()
        assertEquals(GamePhase.IDLE, h.state.phase)

        // Player taps Play online while the warm-up handshake is still in flight
        h.session.findMatch("Asha")
        runCurrent()
        assertEquals(GamePhase.CONNECTING, h.state.phase)

        gate.complete(Unit)
        settle(CONNECT_BEAT_MS)
        assertEquals(1, h.sockets.size)
        assertEquals(GamePhase.SEARCHING, h.state.phase)
        assertEquals("(find-match \"$ME\")", h.socket.sent.last())
    }

    // --- emotes ---

    @Test
    fun `a table-mate's emote doesn't wait behind the table's pacing`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        // The table holds on a bid so it can be read, and the next call queues behind it.
        h.socket.receive("(bid-placed 3 17)", "(bid-placed 0 pass)")
        settle()
        assertEquals(1, h.state.bidsPlaced)

        h.socket.receive("(emote-played 3 laugh)")
        settle()
        assertEquals(1 to "laugh", h.emotes.last())
        assertEquals(1, h.state.bidsPlaced, "the game itself still waits its turn")

        settle(h.profile.bidPauseMs)
        assertEquals(2, h.state.bidsPlaced)
    }

    @Test
    fun `our own emote shows at the tap, and only once`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        assertTrue(h.session.sendEmote("fire"))
        assertEquals(listOf(0 to "fire"), h.emotes)
        h.socket.receive("(emote-played 2 fire)")
        settle()
        assertEquals(listOf(0 to "fire"), h.emotes)
    }

    @Test
    fun `an emote right on top of the last isn't sent or shown`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.session.sendEmote("fire")
        val sent = h.socket.sent.size
        settle(EMOTE_GAP_MS - 1)
        assertFalse(h.session.sendEmote("wow"))
        assertEquals(sent, h.socket.sent.size)
        assertEquals(1, h.emotes.size)

        settle(1)
        assertTrue(h.session.sendEmote("wow"))
        assertEquals("(emote \"$ME\" wow)", h.socket.sent.last())
        assertEquals(0 to "wow", h.emotes.last())
    }

    @Test
    fun `frames that arrived before a drop still play out in order, then the disconnect`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(bid-placed 3 17)", "(bid-placed 0 pass)")
        h.socket.drop()
        settle()
        assertEquals(1, h.state.bidsPlaced)
        assertEquals(0, h.reconnectStates.count { it != null })
        settle(h.profile.bidPauseMs)
        assertEquals(2, h.state.bidsPlaced)
        settle(h.profile.bidPauseMs)
        assertEquals(GamePhase.IDLE, h.state.phase)
    }

    // --- seat translation ---

    @Test
    fun `translates server seats to view seats`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        assertEquals(listOf(ME, "host@x", "g@x", "bot-1"), h.state.seatMembers)

        h.socket.receive("(turn 2)")
        settle()
        assertEquals(0, h.state.activePlayer)
        h.socket.receive("(turn 3)")
        settle()
        assertEquals(1, h.state.activePlayer)
        h.socket.receive("(turn 0)")
        settle()
        assertEquals(2, h.state.activePlayer)
        h.socket.receive("(turn 1)")
        settle()
        assertEquals(3, h.state.activePlayer)

        h.socket.receive("(bid-result (19 . 1))")
        settle()
        assertEquals(3, h.state.bidWinner)

        h.socket.receive("(emote-played 3 laugh)")
        settle()
        assertEquals(1 to "laugh", h.emotes.last())

        h.socket.receive("(played 0 #s(card ace 5 spade 1))")
        settle()
        assertEquals(PlayedCardModel(CardModel("spades-A", Suit.SPADES, Rank.A), 2), h.state.playedCards.last())
    }

    @Test
    fun `reports match scores from our team's side`() = runTest {
        val odd = harness()
        odd.session.joinByLink("Asha", "t")
        settle(CONNECT_BEAT_MS)
        odd.socket.receive(
            "(room-members \"t\" (\"g@x\" \"$ME\" bot-1 \"host@x\"))",
            "(hand-result ((hand . 1) (bidder . 2) (bid . 20) (made . #t) (delta . 2) (evens . 2) (odds . -1) (target . 6)))",
            "(match-over ((winner . odds) (evens . 2) (odds . 6) (hands . 7)))",
        )
        settle()
        assertEquals(MatchSide.US, odd.state.matchWinner)
        assertEquals(6, odd.state.matchUs)
        assertEquals(2, odd.state.matchThem)
        assertEquals(GameAction.HandResult(1, 20, true, -1, 2, 6), odd.actions.filterIsInstance<GameAction.HandResult>().last())
    }

    // --- pacing ---

    @Test
    fun `holds the queue through each pacing pause`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        val pacing = h.profile

        h.socket.receive("(bid-placed 3 17)", "(bid-placed 0 pass)")
        settle()
        assertEquals(1, h.state.bidsPlaced)
        settle(pacing.bidPauseMs - 1)
        assertEquals(1, h.state.bidsPlaced)
        settle(1)
        assertEquals(2, h.state.bidsPlaced)
        settle(pacing.bidPauseMs)

        h.socket.receive("(played 3 #s(card ace 5 spade 1))", "(played 0 #s(card king 3 spade 0))")
        settle()
        assertEquals(1, h.state.playedCards.size)
        settle(pacing.cardPauseMs - 1)
        assertEquals(1, h.state.playedCards.size)
        settle(1)
        assertEquals(2, h.state.playedCards.size)
    }

    @Test
    fun `resolves a full trick on the next turn, read time then winner then sweep`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        val pacing = h.profile
        h.socket.receive(
            "(played 0 #s(card ace 5 spade 1))",
            "(played 1 #s(card king 3 spade 0))",
            "(played 3 #s(card nine 6 spade 2))",
            "(played 2 #s(card seven 0 spade 0))",
            "(turn 3)",
            "(turn 2)",
        )
        settle()
        settle(pacing.cardPauseMs * 4)
        assertEquals(4, h.state.playedCards.size)

        settle(pacing.trickReadMs)
        // the winner is the next leader: server 3 is view 1, their team
        assertEquals(0, h.state.playedCards.size)
        assertEquals(1, h.state.theirTricks)
        assertEquals(3, h.state.theirScore)
        assertNull(h.state.activePlayer) // still sweeping

        settle(pacing.trickResolveMs)
        assertEquals(0, h.state.activePlayer)
    }

    @Test
    fun `our own card renders at once and its broadcast is not rendered twice`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(play-card (cards-played) (game-state (trump-suit . #f) (first-suit . #f)))")
        settle()
        assertEquals(listOf("clubs-J", "hearts-7"), h.legalCards())
        assertTrue(h.play("clubs-J"))
        assertEquals("(card-played \"$ME\" #s(card jack 7 club 3))", h.socket.sent.last())
        assertEquals(1, h.state.playedCards.size)
        assertEquals(listOf("hearts-7"), h.state.hand.map { it.id })
        assertNull(h.state.pendingRequest)

        h.socket.receive("(played 2 #s(card jack 7 club 3))")
        settle()
        assertEquals(1, h.state.playedCards.size)
    }

    @Test
    fun `refuses an illegal play and makes the caller of the exposure trump`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(play-card (cards-played #s(card ace 5 club 1)) (game-state (trump-suit . #f) (first-suit . club)))")
        settle()
        val sent = h.socket.sent.size
        assertFalse(h.play("hearts-7"))
        assertEquals(sent, h.socket.sent.size)

        // void in the suit led, so the call is on offer
        h.socket.receive("(play-card (cards-played #s(card ace 5 spade 1)) (game-state (trump-suit . #f) (first-suit . spade)))")
        settle()
        h.session.exposeTrump()
        assertEquals("(card-played \"$ME\" expose-trump)", h.socket.sent.last())
        h.socket.receive("(play-card (cards-played #s(card ace 5 spade 1)) (game-state (trump-suit . heart) (first-suit . spade)))")
        settle()
        assertEquals(PendingRequest.Play(Suit.SPADES, Suit.HEARTS, mustTrump = true), h.state.pendingRequest)
        assertEquals(listOf("hearts-7"), h.legalCards())
    }

    @Test
    fun `derives the last trick's winner from the final points`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive(
            "(played 0 #s(card ace 5 spade 1))",
            "(played 1 #s(card king 3 spade 0))",
            "(played 3 #s(card nine 6 spade 2))",
            "(played 2 #s(card seven 0 spade 0))",
            "(points-won #hash((0 . 0) (1 . 0) (2 . 3) (3 . 0)))",
        )
        settle()
        settle(h.profile.cardPauseMs * 4 + h.profile.trickReadMs + h.profile.trickResolveMs)
        assertTrue(GameAction.TrickEnded(0, 3) in h.actions)
        assertEquals(GamePhase.HAND_FINISHED, h.state.phase)
        assertEquals(listOf(3, 0, 0, 0), h.state.points)
    }

    @Test
    fun `a deal between hands resets the hand and keeps the match`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive(
            "(points-won #hash((0 . 5) (1 . 5) (2 . 9) (3 . 9)))",
            "(hand-result ((hand . 1) (bidder . 2) (bid . 16) (made . #t) (delta . 1) (evens . 1) (odds . 0) (target . 6)))",
        )
        settle()
        assertEquals(1, h.state.matchUs)

        // only the acting host may deal; here that is host@x
        val sent = h.socket.sent.size
        h.session.nextHand()
        assertEquals(sent, h.socket.sent.size)

        h.socket.receive(MIN_DEAL)
        settle()
        assertEquals(GamePhase.BIDDING, h.state.phase)
        assertEquals(2, h.state.handNumber)
        assertEquals(2, h.state.hand.size)
        assertEquals(1, h.state.matchUs)
    }

    // --- heartbeat ---

    @Test
    fun `pings every 25 seconds until the match ends`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        val pings = { h.socket.sent.count { it == "(ping)" } }
        assertEquals(0, pings())
        settle(PING_INTERVAL_MS - h.profile.dealCompleteMs - 1)
        assertEquals(0, pings())
        settle(1)
        assertEquals(1, pings())
        settle(PING_INTERVAL_MS)
        assertEquals(2, pings())

        h.socket.receive("(match-over ((winner . evens) (evens . 6) (odds . 0) (hands . 7)))")
        settle()
        settle(PING_INTERVAL_MS * 3)
        assertEquals(2, pings())
        assertEquals(GamePhase.FINISHED, h.state.phase)
        assertNull(h.store.activeMatch)
    }

    @Test
    fun `nudge pings an open socket right away`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.nudge()
        assertEquals("(ping)", h.socket.sent.last())
    }

    // --- socket drop and rejoin ---

    private val midHandSnapshot =
        "(game-snapshot ((room . \"their table\") (members \"g@x\" bot-1 \"$ME\" \"host@x\") (your-seat . 2)" +
            " (hand-number . 2) (evens . -2) (odds . 1) (target . 6) (stage . playing)" +
            " (high-bid . #f) (bid-result 17 . 1) (trump . #f) (trump-exposed . #f)" +
            " (your-hand #s(card jack 7 club 3) #s(card seven 0 heart 0)) (trick-leader . 0)" +
            " (trick (0 . #s(card ace 5 heart 1))) (points (0 . 3) (1 . 0) (2 . 4) (3 . 0))" +
            " (tricks (0 . 1) (1 . 0) (2 . 1) (3 . 0)) (last-result . #f) (awaiting . 2)" +
            " (request play-card (cards-played #s(card ace 5 heart 1))" +
            " (game-state (trump-suit . #f) (first-suit . heart)))))"

    @Test
    fun `socket drop retries about every 3s until the snapshot restores`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        val first = h.socket
        assertEquals(emptyList(), h.reconnectStates)

        h.session.dropConnection()
        settle()
        // the model is wiped, the holding state is up, the seat is remembered
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals(emptyList(), h.state.hand)
        assertEquals(listOf<SessionPlace?>(SessionPlace.MATCH), h.reconnectStates)
        assertEquals(ME, h.store.activeMatch)
        assertEquals("Connection lost — trying to rejoin…", h.statuses.last())
        assertEquals(1, h.sockets.size)

        // two attempts fail to connect, each 3s apart
        h.failConnects = 2
        settle(REJOIN_RETRY_MS - 1)
        assertEquals(1, h.connectUrls.size)
        settle(1)
        assertEquals(2, h.connectUrls.size)
        settle(REJOIN_RETRY_MS)
        assertEquals(3, h.connectUrls.size)
        assertEquals(1, h.sockets.size)

        // the third gets through and asks under the same email
        settle(REJOIN_RETRY_MS)
        val second = h.socket
        assertTrue(second !== first)
        assertEquals(listOf(HELLO, NAME, CONNECT), second.sent)
        settle(CONNECT_BEAT_MS)
        assertEquals("(rejoin \"$ME\")", second.sent.last())
        assertEquals("Rejoining your match…", h.statuses.last())

        second.receive(midHandSnapshot)
        settle()
        assertEquals(GamePhase.PLAYING, h.state.phase)
        assertEquals("their table", h.state.roomName)
        assertEquals(listOf("clubs-J", "hearts-7"), h.state.hand.map { it.id })
        assertEquals(listOf(ME, "host@x", "g@x", "bot-1"), h.state.seatMembers)
        assertEquals(2, h.state.playedCards.single().playerIndex) // server seat 0
        assertEquals(0, h.state.activePlayer)
        assertEquals(7, h.state.score) // seats 2 and 0, our team
        assertEquals(2, h.state.tricks)
        assertEquals(17, h.state.finalBid)
        assertEquals(3, h.state.bidWinner)
        assertEquals(-2, h.state.matchUs)
        assertEquals(1, h.state.matchThem)
        assertEquals(PendingRequest.Play(Suit.HEARTS, null), h.state.pendingRequest)
        assertEquals(listOf(SessionPlace.MATCH, null), h.reconnectStates)
        assertEquals("Reconnected — back at the table.", h.statuses.last())

        // the retrying stops, and the restored session is fully live
        settle(REJOIN_RETRY_MS * 5)
        assertEquals(2, h.sockets.size)
        assertTrue(h.play("hearts-7"))
    }

    @Test
    fun `a between-hands snapshot brings the verdict back without a new chip`() = runTest {
        val h = harness()
        h.store.activeMatch = ME
        h.store.playerId = "abc123"
        h.session.rejoinMatch("Asha", ME)
        settle(CONNECT_BEAT_MS)
        h.socket.receive(
            "(game-snapshot ((room . r) (members \"j3\" \"j2\" \"g@x\" \"$ME\") (your-seat . 3)" +
                " (hand-number . 1) (evens . 1) (odds . 0) (target . 6) (stage . between-hands)" +
                " (high-bid 16 . 0) (bid-result 16 . 0) (trump . diamond) (trump-exposed . #t)" +
                " (your-hand) (trick-leader . 3) (trick) (points (0 . 10) (1 . 6) (2 . 9) (3 . 3))" +
                " (tricks (0 . 3) (1 . 2) (2 . 2) (3 . 1))" +
                " (last-result (hand . 1) (bidder . 0) (bid . 16) (made . #t) (delta . 1)" +
                " (evens . 1) (odds . 0) (target . 6)) (awaiting . #f) (request . #f)))"
        )
        settle()
        assertEquals(GamePhase.HAND_FINISHED, h.state.phase)
        assertTrue(h.state.isHost)
        assertEquals(0, h.state.matchUs)
        assertEquals(1, h.state.matchThem)
        assertEquals(1, h.actions.count { it is GameAction.HandResult })
        assertEquals(emptyList(), h.state.handResults)
        h.session.nextHand()
        assertEquals("(next-hand \"$ME\")", h.socket.sent.last())
    }

    @Test
    fun `frames already received are handled before the disconnect`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(turn 3)")
        h.session.dropConnection()
        settle()
        assertTrue(GameAction.ActivePlayerChanged(1) in h.actions)
        assertEquals(GamePhase.IDLE, h.state.phase)
    }

    @Test
    fun `a dead match ends the retries`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.session.dropConnection()
        settle()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        h.socket.receive("(no-running-game)")
        settle()
        assertNull(h.store.activeMatch)
        assertEquals(listOf(SessionPlace.MATCH, null), h.reconnectStates)
        assertEquals("That match has ended.", h.statuses.last())
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(2, h.sockets.size)
    }

    @Test
    fun `an answer that came after the match leaves its result up`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        // a card we asked the server about, just as the match ended
        h.socket.receive("(match-over ((winner . evens) (evens . 6) (odds . 0) (hands . 7)))", "(no-running-game)")
        settle()
        assertEquals(GamePhase.FINISHED, h.state.phase)
        assertEquals(MatchSide.US, h.state.matchWinner)
        assertFalse("That match has ended." in h.statuses)
        assertFalse(h.socket.closed)
    }

    @Test
    fun `a drop with no match in progress does not retry`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.dropConnection()
        settle()
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.sockets.size)
        assertEquals(emptyList(), h.reconnectStates)
        assertEquals("Disconnected from the game server.", h.statuses.last())

        // and a fresh start works
        h.session.findMatch("Asha")
        settle()
        assertEquals(2, h.sockets.size)
    }

    @Test
    fun `an idle standings disconnect stays quiet on the start screen`() = runTest {
        val h = harness()
        h.session.warmStandings("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.dropConnection()
        settle()
        assertFalse(h.statuses.any { it.contains("Disconnected", ignoreCase = true) })
        assertEquals(GamePhase.IDLE, h.state.phase)
    }

    @Test
    fun `a failed connect with no match reports and stays idle`() = runTest {
        val h = harness()
        h.failConnects = 9
        h.session.findMatch("Asha")
        settle(CONNECT_RETRY_MS * 2)
        assertEquals("The game isn't answering. Check your connection and try again.", h.statuses.last())
        assertEquals(List(3) { "could not connect to ws://test" }, h.connectFailures) // for the log, never the player
        assertEquals(GamePhase.IDLE, h.state.phase)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(3, h.connectUrls.size)

        // pressed again, it gets as many tries again
        h.session.findMatch("Asha")
        settle(CONNECT_RETRY_MS * 2)
        assertEquals(6, h.connectUrls.size)
    }

    @Test
    fun `a connect that fails twice still finds players`() = runTest {
        val h = harness()
        h.failConnects = 2
        h.session.findMatch("Asha")
        settle()
        assertEquals(GamePhase.CONNECTING, h.state.phase)
        assertEquals("Still connecting…", h.statuses.last())
        settle(CONNECT_RETRY_MS - 1)
        assertEquals(1, h.connectUrls.size)
        settle(1)
        assertEquals(2, h.connectUrls.size)
        settle(CONNECT_RETRY_MS + CONNECT_BEAT_MS)
        assertEquals(GamePhase.SEARCHING, h.state.phase)
        assertEquals("", h.statuses.last())
        assertEquals(1, h.sockets.size)
        assertEquals(FIND, h.socket.sent.last())
    }

    @Test
    fun `going back while connecting stops the tries at once`() = runTest {
        val h = harness()
        h.failConnects = 1
        h.session.findMatch("Asha")
        settle()
        h.session.goHome()
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.connectUrls.size)
        assertEquals(emptyList(), h.sockets)
        assertEquals(GamePhase.IDLE, h.state.phase)

        // and in the middle of a try, then pressed again: only the new one goes through
        h.connectGate = CompletableDeferred()
        h.session.findMatch("Asha")
        settle()
        h.session.goHome()
        h.session.findMatch("Asha")
        h.connectGate!!.complete(Unit)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(3, h.connectUrls.size)
        assertEquals(1, h.sockets.size)
        assertEquals(1, h.socket.sent.count { it == FIND })
    }

    @Test
    fun `the quiet warm-up tries once, unless the player asks for something meanwhile`() = runTest {
        val h = harness()
        h.failConnects = 1
        h.session.warmStandings("Asha")
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.connectUrls.size)
        assertEquals(emptyList(), h.statuses)

        h.failConnects = 1
        h.connectGate = CompletableDeferred()
        h.session.warmStandings("Asha")
        settle()
        h.session.findMatch("Asha")
        h.connectGate!!.complete(Unit)
        settle(CONNECT_RETRY_MS + CONNECT_BEAT_MS)
        assertEquals(3, h.connectUrls.size)
        assertEquals(GamePhase.SEARCHING, h.state.phase)
    }

    @Test
    fun `already-in-match rejoins instead of arguing`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error already-in-match)")
        settle()
        assertEquals("(rejoin \"$ME\")", h.socket.sent.last())
    }

    @Test
    fun `a stale invite hands back a working start screen`() = runTest {
        val h = harness()
        h.session.joinByLink("Asha", "gone")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(error \"no-such-room\")")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertEquals("That table is no longer open.", h.statuses.last())
        assertTrue(h.socket.closed)
        assertEquals(emptyList(), h.reconnectStates)
    }

    // --- a card the server doesn't take ---

    // Our turn at seat 2, with the jack of clubs already laid on the table here. Returns the server's state.
    private fun TestScope.laidACard(h: Harness): String {
        seatedAtTwo(h)
        h.socket.receive("($OUR_TURN)")
        settle()
        assertTrue(h.play("clubs-J"))
        assertEquals(listOf("hearts-7"), h.state.hand.map { it.id })
        return "(game-snapshot ((room . \"their table\") (members \"g@x\" bot-1 \"$ME\" \"host@x\") (your-seat . 2) " +
            "(hand-number . 1) (evens . 0) (odds . 0) (target . 6) (stage . playing) (high-bid . #f) (bid-result 17 . 1) " +
            "(trump . #f) (trump-exposed . #f) (your-hand $JACK $SEVEN) (trick-leader . 2) (trick) " +
            "(points (0 . 0) (1 . 0) (2 . 0) (3 . 0)) (tricks (0 . 0) (1 . 0) (2 . 0) (3 . 0)) (last-result . #f) " +
            "(awaiting . 2) (request $OUR_TURN)))"
    }

    @Test
    fun `a refused card comes back from the server's state, with the reason`() = runTest {
        val h = harness()
        val table = laidACard(h)
        h.socket.receive("(error invalid-card)", "(error invalid-card)")
        settle()
        assertEquals(1, h.socket.sent.count { it == "(rejoin \"$ME\")" })
        val said = h.statuses.size
        h.socket.receive(table)
        settle()
        assertEquals(listOf("clubs-J", "hearts-7"), h.state.hand.map { it.id })
        assertEquals(emptyList(), h.state.playedCards)
        assertEquals(PendingRequest.Play(null, null, false), h.state.pendingRequest)
        assertEquals(listOf("You must follow suit while you can."), h.cardsReturned)
        assertTrue(h.statuses.drop(said).none { it.startsWith("Reconnected") })
        assertEquals(1, h.sockets.size)
        // and the next refusal is put right too
        assertTrue(h.play("hearts-7"))
        h.socket.receive("(error invalid-card)")
        settle()
        assertEquals(2, h.socket.sent.count { it == "(rejoin \"$ME\")" })
    }

    @Test
    fun `a card refused for not being trump still has to be one`() = runTest {
        val h = harness()
        val table = laidACard(h)
        h.socket.receive("(error must-play-trump)", table)
        settle()
        assertEquals(PendingRequest.Play(null, null, true), h.state.pendingRequest)
        assertEquals(listOf("You called for the trump, so you must play one."), h.cardsReturned)
    }

    @Test
    fun `a card that came too late goes back when the server had already played another`() = runTest {
        val h = harness()
        val table = laidACard(h)
        h.socket.receive("(timed-out 2)", "(played 2 $SEVEN)")
        settle()
        assertEquals("(rejoin \"$ME\")", h.socket.sent.last())
        assertEquals(listOf("hearts-7"), h.state.hand.map { it.id }) // not both gone
        h.socket.receive(
            table.replace("$JACK $SEVEN", JACK).replace("(trick)", "(trick (2 . $SEVEN))")
                .replace("(awaiting . 2) (request $OUR_TURN)", "(awaiting . 3) (request . #f)")
        )
        settle()
        assertEquals(listOf("clubs-J"), h.state.hand.map { it.id })
        assertEquals(listOf("hearts-7"), h.state.playedCards.map { it.card.id })
        assertEquals(listOf("Time's up — another card was played for you"), h.cardsReturned)
    }

    @Test
    fun `nothing is asked for when the card is taken`() = runTest {
        val h = harness()
        laidACard(h)
        h.socket.receive("(played 2 $JACK)", "(played 3 #s(card nine 6 club 2))")
        settle()
        assertTrue(h.socket.sent.none { it.startsWith("(rejoin") })
        assertEquals(listOf("clubs-J", "clubs-9"), h.state.playedCards.map { it.card.id })
    }

    // --- leaving ---

    @Test
    fun `leaving the match tells the server and never retries`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        val socket = h.socket
        h.session.leaveMatch()
        assertEquals("(leave-game \"$ME\")", socket.sent.last())
        assertTrue(socket.closed)
        assertNull(h.store.activeMatch)
        assertEquals(cleared, h.state)
        assertEquals("You left the match.", h.statuses.last())
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.sockets.size)
    }

    @Test
    fun `abandoning during the retry gap forgets the seat`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.session.dropConnection()
        settle()
        h.session.stopReturning()
        assertNull(h.store.activeMatch)
        assertEquals(listOf(SessionPlace.MATCH, null), h.reconnectStates)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.sockets.size)
    }

    @Test
    fun `abandoning while a retry is connected is an explicit leave`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.session.dropConnection()
        settle()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        val retry = h.socket
        h.session.stopReturning()
        assertEquals("(leave-game \"$ME\")", retry.sent.last())
        assertTrue(retry.closed)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(2, h.sockets.size)
    }

    // Abandoned with no connection to say so on, and the app then opened afresh.
    private fun TestScope.leftOffline(seat: TestScope.(Harness) -> Unit): Harness {
        val before = harness()
        seat(before)
        before.session.dropConnection()
        settle()
        before.session.stopReturning()
        return Harness(backgroundScope, before.store)
    }

    @Test
    fun `a match abandoned offline is left before anything else, and the next table waits for the old seat`() = runTest {
        val h = leftOffline { seatedAtTwo(it) }
        h.session.createTable("Asha")
        settle()
        assertEquals(listOf(HELLO, NAME, CONNECT), h.socket.sent)
        h.socket.receive("user-reconnected")
        settle()
        assertEquals("(leave-game \"$ME\")", h.socket.sent.last())
        assertEquals(1, h.sockets.size)
        h.socket.receive("(leaving)")
        settle(CONNECT_BEAT_MS)
        assertTrue(h.sockets[0].closed)
        assertEquals(2, h.sockets.size)
        assertTrue(h.sockets[1].sent.none { it.startsWith("(leave") })

        h.socket.receive("(name-set \"Asha\")", "(error already-in-match)")
        settle()
        assertEquals("Leaving your last match…", h.statuses.last())
        assertTrue(h.socket.sent.none { it.startsWith("(rejoin") })
        settle(1_000)
        assertEquals(2, h.socket.sent.count { it.startsWith("(make-room") })
        h.socket.receive("room-created", "(game-aborted)") // the old match's end, a moment late
        settle()
        assertEquals(GamePhase.LOBBY, h.state.phase)
        assertNull(h.store.left)
    }

    @Test
    fun `a match abandoned offline is left under the name it was played under`() = runTest {
        val h = leftOffline { seatedAtTwo(it) }
        h.session.findMatch("Ravi")
        settle()
        h.socket.receive("user-connected")
        settle()
        assertEquals("(leave-game \"$ME\")", h.socket.sent.last())
        h.socket.receive("not-in-a-game")
        settle(CONNECT_BEAT_MS)
        assertEquals("(find-match \"ravi-abc123@game.local\")", h.socket.sent.last())
        // a search called off in the meantime isn't asked for again
        h.socket.receive("(error already-in-match)")
        settle()
        h.session.cancelSearch()
        settle(1_000)
        assertEquals("(cancel-search \"ravi-abc123@game.local\")", h.socket.sent.last())
    }

    @Test
    fun `leaving while offline is remembered until it is delivered`() = runTest {
        val h = leftOffline { seatedAtTwo(it) }
        h.failConnects = 1
        h.session.createTable("Asha")
        settle()
        assertEquals(false, h.store.left?.told)
        settle(CONNECT_RETRY_MS)
        h.socket.drop() // before the server says anything
        settle()
        assertEquals(false, h.store.left?.told)
        settle(CONNECT_RETRY_MS)
        assertEquals(2, h.sockets.size)
        settle(10_000) // nor does this one
        assertTrue(h.socket.closed)
        assertEquals(false, h.store.left?.told)
        assertEquals(GamePhase.IDLE, h.state.phase)
        h.session.createTable("Asha")
        settle()
        h.socket.receive("(error wrong-player-key)")
        settle()
        assertNull(h.store.left) // the server won't have it, so it can't stand in the way
    }

    @Test
    fun `a note of leaving can't end a later match`() = runTest {
        val note = LeftSeat(ME, null, System.currentTimeMillis(), told = false)
        val host = harness()
        host.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        host.store.left = note
        host.socket.receive("room-created")
        settle()
        assertNull(host.store.left)

        val guest = harness()
        waitingGuest(guest)
        guest.store.left = note
        guest.socket.receive("(game-started)", MIN_DEAL)
        settle()
        assertNull(guest.store.left)

        val old = harness()
        old.store.left = note.copy(at = System.currentTimeMillis() - 13 * 3_600_000L)
        old.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        assertEquals(1, old.sockets.size)
        assertNull(old.store.left)
    }

    @Test
    fun `an old seat that never comes free is given up on`() = runTest {
        val h = harness()
        h.store.left = LeftSeat(ME, null, System.currentTimeMillis(), told = true)
        h.session.joinByLink("Asha", "their table")
        settle(CONNECT_BEAT_MS)
        assertEquals(1, h.sockets.size)
        repeat(21) {
            h.socket.receive("(error already-in-match)")
            settle(1_000)
        }
        assertEquals(21, h.socket.sent.count { it.startsWith("(join-room") })
        assertEquals("Your last table is still finishing. Try again in a moment.", h.statuses.last())
        assertEquals(GamePhase.IDLE, h.state.phase)
    }

    @Test
    fun `a waiting table left offline is left before anything else`() = runTest {
        val h = leftOffline { waitingGuest(it) }
        h.session.warmStandings("Asha")
        settle()
        h.socket.receive("user-reconnected")
        settle()
        assertEquals("(leave-game \"$ME\")", h.socket.sent.last()) // it may have started without us
        h.socket.receive("not-in-a-game")
        settle()
        assertEquals("(leave-room \"their table\" \"$ME\")", h.socket.sent.last())
        h.socket.receive("room-left")
        settle()
        assertEquals(2, h.sockets.size)
        assertEquals(true, h.store.left?.told)
    }

    @Test
    fun `destroy stops the retries but keeps the stored match`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.session.dropConnection()
        settle()
        h.session.destroy()
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.sockets.size)
        assertEquals(ME, h.session.storedActiveMatch()?.email)
        assertEquals("asha", h.session.storedActiveMatch()?.name?.lowercase())
    }

    @Test
    fun `going home after a match allows a fresh connection`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(match-over ((winner . evens) (evens . 6) (odds . 0) (hands . 7)))")
        settle()
        val finished = h.socket
        h.session.goHome()
        assertTrue(finished.closed)
        assertEquals(cleared, h.state)
        h.session.findMatch("Asha")
        settle()
        assertEquals(2, h.sockets.size)
    }

    // --- abandonment gate ---

    @Test
    fun `the abandon gate reports and resolves`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(seat-abandoned 3 \"host-abc999@game.local\")")
        settle()
        assertEquals("host", h.abandoned.last())
        h.session.resolveAbandon(AbandonChoice.REPLACE)
        assertEquals("(replace-with-bot \"$ME\")", h.socket.sent.last())
        h.socket.receive("(seat-replaced 3 bot-7 (\"g@x\" bot-1 \"$ME\" bot-7))")
        settle()
        assertEquals(1, h.resolved)
        assertEquals(listOf(ME, "bot-7", "g@x", "bot-1"), h.state.seatMembers)
        // bot-7 would be "Asha", but we are Asha: it takes the next free name
        assertEquals("Nikhil", h.state.seatNames?.get(1))
    }

    @Test
    fun `kick and emote send the right frames`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("room-created")
        settle()
        h.session.kick("bot-1")
        assertEquals("(kick-from-room \"Asha's table #t4g\" \"$ME\" \"bot-1\")", h.socket.sent.last())
        val sent = h.socket.sent.size
        h.session.kick(ME) // never ourselves
        h.session.sendEmote("fire") // not in a match yet
        assertEquals(sent, h.socket.sent.size)

        h.socket.receive("(room-members \"r\" (bot-3 bot-2 bot-1 \"$ME\"))", MIN_DEAL)
        settle()
        h.session.sendEmote("fire")
        assertEquals("(emote \"$ME\" fire)", h.socket.sent.last())
    }

    // --- update-required ---

    @Test
    fun `update-required mid-retry stops the retries and reports`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.session.dropConnection()
        settle()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        assertEquals(2, h.sockets.size)

        h.socket.receive("(update-required 2)")
        settle()
        assertEquals(listOf(2), h.updates)
        assertEquals(listOf(SessionPlace.MATCH, null), h.reconnectStates)
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertTrue(h.socket.closed)
        settle(REJOIN_RETRY_MS * 10)
        assertEquals(2, h.sockets.size)
        // the seat stays stored, so the updated app can still rejoin
        assertEquals(ME, h.store.activeMatch)
    }

    @Test
    fun `an answer inside the connect beat stops the intent from being sent`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle()
        h.socket.receive("(update-required 3)")
        settle(CONNECT_BEAT_MS)
        assertEquals(listOf(HELLO, NAME, CONNECT), h.socket.sent)
        assertEquals(listOf(3), h.updates)
        assertTrue(h.socket.closed)
    }

    @Test
    fun `after update-required no new connection is attempted`() = runTest {
        val h = harness()
        h.session.findMatch("Asha")
        settle()
        h.socket.receive("(update-required 2)")
        settle(CONNECT_BEAT_MS)
        h.session.createTable("Asha")
        h.session.joinByLink("Asha", "t")
        settle()
        assertEquals(1, h.connectUrls.size)
        assertEquals(listOf(2, 2, 2), h.updates)
    }

    @Test
    fun `a socket closed by the server after update-required does not retry`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(update-required 2)")
        h.session.dropConnection()
        settle()
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.sockets.size)
        assertEquals(emptyList(), h.reconnectStates)
        assertEquals(listOf(2), h.updates)
    }

    // --- a friends' table, across drops ---

    private val lobbyMembers = "(\"g@x\" bot-1 \"$ME\" \"host@x\")"

    // A guest waiting at a friends' table.
    private fun TestScope.waitingGuest(h: Harness) {
        h.session.joinByLink("Asha", "their table")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(room-members \"their table\" $lobbyMembers 6 (\"g@x\" bot-1 \"$ME\" \"host@x\"))", "room-joined")
        settle()
    }

    @Test
    fun `a drop in the lobby brings a guest back to the same table`() = runTest {
        val h = harness()
        waitingGuest(h)
        assertEquals("their table", h.store.lobby?.room)

        h.session.dropConnection()
        settle()
        assertEquals(listOf<SessionPlace?>(SessionPlace.LOBBY), h.reconnectStates)
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        assertEquals("(join-room \"their table\" \"$ME\")", h.socket.sent.last())
        h.socket.receive("(room-members \"their table\" $lobbyMembers 6 (\"g@x\" bot-1 \"$ME\" \"host@x\"))", "room-joined")
        settle()
        assertEquals(listOf(SessionPlace.LOBBY, null), h.reconnectStates)
        assertEquals(GamePhase.LOBBY, h.state.phase)
        assertEquals("their table", h.state.roomName)
        assertFalse(h.state.isHost)
        assertFalse(h.state.online)
    }

    @Test
    fun `a host whose app was closed comes back as the host of a renamed table`() = runTest {
        val h = harness()
        h.store.lobby = StoredLobby(ME, "Asha's table #t4g (2)", System.currentTimeMillis())
        val lobby = h.session.storedLobby()!!
        h.session.returnToTable("Asha", lobby.email, lobby.room)
        settle(CONNECT_BEAT_MS)
        assertEquals("(join-room \"Asha's table #t4g (2)\" \"$ME\")", h.socket.sent.last())
        h.socket.receive("(room-members \"Asha's table #t4g (2)\" (bot-2 bot-1 \"g@x\" \"$ME\") 2)")
        settle()
        assertTrue(h.state.isHost)
        assertEquals(2, h.state.matchTarget)
        h.session.startGame()
        assertEquals("(start-game \"Asha's table #t4g (2)\")", h.socket.sent.last())
    }

    @Test
    fun `a table left behind long ago is not gone back to`() = runTest {
        val h = harness()
        h.store.lobby = StoredLobby(ME, "their table", System.currentTimeMillis() - 16 * 60_000)
        assertNull(h.session.storedLobby())
        assertNull(h.store.lobby)
    }

    @Test
    fun `a table that closed while we were away is said clearly`() = runTest {
        val h = harness()
        waitingGuest(h)
        h.session.dropConnection()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        h.socket.receive("(error no-such-room)")
        settle()
        assertEquals(listOf("their table"), h.refusals)
        assertEquals(listOf(SessionPlace.LOBBY, null), h.reconnectStates)
        assertNull(h.store.lobby)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(2, h.sockets.size)

        val host = harness()
        host.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        host.socket.receive("room-created")
        settle()
        host.session.dropConnection()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        host.socket.receive("(error no-such-room)")
        settle()
        assertEquals("Your table closed while you were away. Open a new one to play.", host.statuses.last())
        assertEquals(emptyList(), host.refusals)
    }

    @Test
    fun `our own closed table is known by its tag, whatever we are called now`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("room-created")
        settle()
        h.session.rename("Birju")
        h.session.dropConnection()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        h.socket.receive("(error no-such-room)")
        settle()
        assertEquals("Your table closed while you were away. Open a new one to play.", h.statuses.last())
        assertEquals(emptyList(), h.refusals)
    }

    @Test
    fun `leaving the table from the holding screen gives the seat up`() = runTest {
        val h = harness()
        waitingGuest(h)
        h.session.dropConnection()
        settle(REJOIN_RETRY_MS + CONNECT_BEAT_MS)
        h.session.stopReturning()
        assertEquals("(leave-room \"their table\" \"$ME\")", h.socket.sent.last())
        assertEquals("You left the table.", h.statuses.last())
        assertNull(h.store.lobby)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(2, h.sockets.size)
    }

    @Test
    fun `leaving, being removed and starting all forget the waiting table`() = runTest {
        for (end in listOf("room-left", "(removed-from-room)", "(room-closed)", "(game-started)\u0000$MIN_DEAL")) {
            val h = harness()
            waitingGuest(h)
            h.socket.receive(*end.split('\u0000').toTypedArray())
            settle()
            assertNull(h.store.lobby, end)
        }
    }

    @Test
    fun `says who is away, and when they are back`() = runTest {
        val h = harness()
        waitingGuest(h)
        h.socket.receive(
            "(room-members \"their table\" $lobbyMembers 6 (\"g@x\" bot-1 \"$ME\" \"host@x\") (\"host@x\"))",
            "(player-disconnected \"host@x\" 300)",
        )
        settle()
        assertEquals(listOf("host@x"), h.state.lobbyAway)
        assertEquals("host is away. Their seat is kept for 5 minutes.", h.statuses.last())
        h.socket.receive(
            "(player-reconnected \"host@x\")",
            "(room-members \"their table\" $lobbyMembers 6 (\"g@x\" bot-1 \"$ME\" \"host@x\"))",
        )
        settle()
        assertEquals(emptyList(), h.state.lobbyAway)
        assertEquals("host is back.", h.statuses.last())
    }

    @Test
    fun `a refused start names who is away, once`() = runTest {
        val h = harness()
        waitingGuest(h)
        h.socket.receive("(start-game-failed room-not-ready (\"g@x\" \"host@x\"))", "(player-disconnected \"g@x\" 280)", "(player-disconnected \"host@x\" 200)")
        settle()
        assertEquals("g and host are away. Wait for them, or remove them from the table.", h.statuses.last())
        h.socket.receive("(start-game-failed room-not-ready)")
        settle()
        assertEquals("The table needs 4 players before the game can start.", h.statuses.last())
    }

    @Test
    fun `a table we have not asked to go back to does not seat us`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle()
        h.socket.receive("(room-members \"their table\" $lobbyMembers 6)")
        settle()
        assertEquals(GamePhase.IDLE, h.state.phase)
    }

    @Test
    fun `a table is called what the server calls it`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(table-name \"Asha's table #t4g (2)\")", "room-created")
        settle()
        assertEquals("Asha's table #t4g (2)", h.state.roomName)
        assertEquals("Asha's table #t4g (2)", h.store.lobby?.room)
        h.session.addBot()
        assertEquals("(add-bot-to-room \"Asha's table #t4g (2)\")", h.socket.sent.last())
    }

    // --- another device ---

    @Test
    fun `another device taking over stops everything until it is asked back`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(session-replaced)", "(error user-not-connected)")
        settle()
        assertEquals(listOf(SessionPlace.MATCH), h.replacedAt)
        assertEquals(GamePhase.IDLE, h.state.phase)
        assertTrue(h.socket.closed)
        assertEquals("", h.statuses.last())
        settle(60_000)
        h.session.nudge()
        assertEquals(1, h.sockets.size)
        assertEquals(ME, h.store.activeMatch)

        h.session.playHere("Asha", SessionPlace.MATCH)
        settle(CONNECT_BEAT_MS)
        assertEquals("(rejoin \"$ME\")", h.socket.sent.last())
        h.socket.receive(midHandSnapshot)
        settle()
        assertEquals(GamePhase.PLAYING, h.state.phase)
    }

    @Test
    fun `another device taking over a table, a search, or nothing`() = runTest {
        val lobby = harness()
        waitingGuest(lobby)
        lobby.socket.receive("(session-replaced)")
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(listOf(SessionPlace.LOBBY), lobby.replacedAt)
        assertEquals(1, lobby.sockets.size)
        lobby.session.playHere("Asha", SessionPlace.LOBBY)
        settle(CONNECT_BEAT_MS)
        assertEquals("(join-room \"their table\" \"$ME\")", lobby.socket.sent.last())

        val search = harness()
        search.session.findMatch("Asha")
        settle(CONNECT_BEAT_MS)
        search.socket.receive("(session-replaced)")
        settle()
        assertEquals(listOf(SessionPlace.SEARCH), search.replacedAt)
        search.session.playHere("Asha", SessionPlace.SEARCH)
        settle(CONNECT_BEAT_MS)
        assertEquals(FIND, search.socket.sent.last())

        val idle = harness()
        idle.session.showStandings("Asha")
        settle()
        idle.socket.receive("(session-replaced)")
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(emptyList(), idle.replacedAt)
        assertEquals(1, idle.sockets.size)
    }

    // --- the vote ---

    @Test
    fun `a returning voter sees the vote again`() = runTest {
        val h = harness()
        h.session.rejoinMatch("Asha", ME)
        settle(CONNECT_BEAT_MS)
        h.socket.receive(midHandSnapshot.dropLast(2) + " (turn-ends-in . #f) (vote (seat . 0) (email . \"g@x\"))))")
        settle()
        assertEquals(listOf("g"), h.abandoned)
        assertEquals("g abandoned the match.", h.statuses.last())
    }

    @Test
    fun `a vote called off says the player is back, and a bot says it takes over`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(seat-abandoned 0 \"g@x\")", "(seat-replaced 0 \"g@x\" (\"g@x\" bot-1 \"$ME\" \"host@x\"))")
        settle()
        assertEquals(1, h.resolved)
        assertEquals("g is back.", h.statuses.last())
        h.socket.receive("(seat-abandoned 0 \"g@x\")", "(seat-replaced 0 bot-7 (bot-7 bot-1 \"$ME\" \"host@x\"))")
        settle()
        assertEquals(2, h.resolved)
        assertTrue(h.statuses.last().endsWith("takes over the seat."))
    }

    @Test
    fun `says when a bot took our seat`() = runTest {
        val h = harness()
        h.session.rejoinMatch("Asha", ME)
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(no-running-game replaced)")
        settle()
        assertEquals("You were away too long, so a bot took your seat in that match.", h.statuses.last())
    }

    // --- time limits ---

    @Test
    fun `clocks run for bids and trump, and between hands for the deal`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(turn-timer 2 45)", "(turn-timer 3 45)")
        settle()
        assertEquals(listOf(0 to 45, 1 to 45), h.turnClocks)

        h.socket.receive("(points-won #hash((0 . 10) (1 . 6) (2 . 9) (3 . 3)))", HAND_RESULT, "(turn-timer 1 60)")
        settle()
        assertEquals(listOf(60), h.dealClocks)
        assertEquals(2, h.turnClocks.size)

        h.socket.receive(MIN_DEAL, "(turn-timer 1 45)")
        settle()
        assertEquals(3 to 45, h.turnClocks.last())
        assertEquals(1, h.dealClocks.size)
    }

    @Test
    fun `the first clock of a match reaches the right seat while the deal still shows`() = runTest {
        val h = harness()
        h.dealHold = 5_000
        h.session.joinByLink("Asha", "their table")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(room-members \"their table\" $lobbyMembers)", "(game-started)", MIN_DEAL, "(turn 0)", "(turn-timer 0 45)")
        settle()
        assertEquals(listOf(2 to 45), h.turnClocks)
    }

    @Test
    fun `the trump the server chose for us is shown`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        h.socket.receive("(bid-result (16 . 2))", "(choose-trump)", "(turn-timer 2 45)", "(timed-out 2)", "(trump-selected club)")
        settle()
        assertEquals(listOf(0), h.timeouts)
        assertEquals(Suit.CLUBS, h.state.trumpSuit)
        assertFalse(h.state.trumpExposed)
        assertNull(h.state.pendingRequest)
    }

    @Test
    fun `the deal is ours to make, and we are told when the server made it`() = runTest {
        val h = harness()
        h.session.createTable("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("room-created", "(room-members \"Asha's table #t4g\" (bot-3 bot-2 bot-1 \"$ME\") 6)", "(game-started)", MIN_DEAL)
        settle(h.profile.dealCompleteMs)
        repeat(2) { round ->
            h.socket.receive("(points-won #hash((0 . 10) (1 . 6) (2 . 9) (3 . 3)))", HAND_RESULT)
            settle(100)
            if (round == 0) h.session.nextHand()
            h.socket.receive(MIN_DEAL)
            settle(h.profile.dealCompleteMs)
            assertEquals(round, h.dealtForUs)
        }
    }

    @Test
    fun `a between-hands snapshot says when the next hand deals itself`() = runTest {
        val h = harness()
        h.session.rejoinMatch("Asha", ME)
        settle(CONNECT_BEAT_MS)
        h.socket.receive(
            midHandSnapshot.replace("(stage . playing)", "(stage . between-hands)").replace("(awaiting . 2)", "(awaiting . #f)")
                .dropLast(2) + " (next-hand-in . 41)))"
        )
        settle()
        assertEquals(listOf(41), h.dealClocks)
        assertEquals(emptyList(), h.turnClocks)
    }

    // --- hands won ---

    @Test
    fun `hands won come from the server, for our side, and survive a reconnect`() = runTest {
        val h = harness()
        h.session.rejoinMatch("Asha", ME)
        settle(CONNECT_BEAT_MS)
        h.socket.receive(midHandSnapshot.dropLast(2) + " (hands-won (evens . 3) (odds . 1))))")
        settle()
        assertEquals(3, h.state.handsWon)
        h.socket.receive(HAND_RESULT.replace("(target . 6)", "(target . 6) (hands-won (evens . 4) (odds . 1))"))
        settle()
        assertEquals(4, h.state.handsWon)
        h.socket.receive("(match-over ((winner . evens) (evens . 6) (odds . 1) (hands . 6) (hands-won . ((evens . 5) (odds . 1)))))")
        settle()
        assertEquals(5, h.state.handsWon)
    }

    @Test
    fun `hands won stay unknown when the server can't say`() = runTest {
        val h = harness()
        h.session.rejoinMatch("Asha", ME)
        settle(CONNECT_BEAT_MS)
        h.socket.receive(midHandSnapshot.dropLast(2) + " (hands-won . #f)))", "(match-over ((winner . odds) (evens . 0) (odds . 6) (hands . 6) (hands-won . #f)))")
        settle()
        assertNull(h.state.handsWon)
    }

    // --- names (17) ---

    @Test
    fun `the name goes ahead of connect-user on every connection, and the id stays the same`() = runTest {
        val h = harness()
        h.store.playerId = "zzz999"
        h.session.findMatch("മീര")
        settle(CONNECT_BEAT_MS)
        assertEquals(
            listOf(HELLO, "(set-name \"മീര\")", "(connect-user \"player-zzz999@game.local\" \"none\" \"key1\")"),
            h.socket.sent.take(3),
        )
        assertEquals("zzz999", h.store.playerId)
        assertEquals("മീര", h.store.playerName)

        val nameless = harness()
        nameless.session.warmStandings("")
        settle()
        assertEquals("(set-name \"\")", nameless.socket.sent[1])
    }

    @Test
    fun `a rename stays on the same connection with the same email`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.findMatch("ആശ")
        settle()
        assertEquals(1, h.sockets.size)
        assertEquals(listOf("(set-name \"ആശ\")", FIND), h.socket.sent.takeLast(2))
    }

    @Test
    fun `a rename in a match changes only the name`() = runTest {
        val h = harness()
        seatedAtTwo(h)
        val before = h.state
        h.session.rename("ആശ")
        assertEquals("(set-name \"ആശ\")", h.socket.sent.last())
        h.socket.receive("(name-set \"ആശ\")", "(player-names ((\"$ME\" \"ആശ\")))")
        settle()
        assertEquals("ആശ", h.state.seatNames?.first())
        assertEquals(before.copy(names = h.state.names, seatNames = h.state.seatNames), h.state)
        assertEquals(1, h.sockets.size)
    }

    @Test
    fun `our table is called what the server calls us`() = runTest {
        val h = harness()
        h.session.createTable("Bot 7", target = 2)
        settle()
        h.socket.receive("(name-set \"\")")
        settle(CONNECT_BEAT_MS)
        assertEquals("(make-room \"bot-7-abc123@game.local\" \"Player's table #t4g\" 2)", h.socket.sent.last())
    }

    @Test
    fun `a table waits for the answer to a rename, but not for ever`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(name-set \"Asha\")")
        settle()
        h.session.createTable("  Zoë   Ann")
        settle(NAME_WAIT_MS - 1)
        assertTrue(h.socket.sent.none { it.startsWith("(make-room") })
        h.socket.receive("(name-set \"Zoë Ann\")")
        settle()
        assertEquals("(make-room \"$ME\" \"Zoë Ann's table #t4g\" 6)", h.socket.sent.last())
        settle(NAME_WAIT_MS)
        assertEquals(1, h.socket.sent.count { it.startsWith("(make-room") })
    }

    @Test
    fun `the names the server tells are used for seats and notes, and for this connection only`() = runTest {
        val h = harness()
        h.session.joinByLink("Asha", "their table")
        settle(CONNECT_BEAT_MS)
        h.socket.receive(
            "(player-names ((\"$ME\" \"Asha\") (\"player-q1w2e3@x\" \"അരുൺ\") (\"jos-r4t5y6@game.local\" \"José\")))",
            "(room-members \"their table\" (\"player-q1w2e3@x\" bot-1 \"$ME\" \"jos-r4t5y6@game.local\"))",
            "(game-started)",
            MIN_DEAL,
        )
        settle()
        settle(h.profile.dealCompleteMs)
        assertEquals(listOf("Asha", "José", "അരുൺ", "Mira"), h.state.seatNames)
        h.socket.receive("(player-disconnected \"jos-r4t5y6@game.local\" 60)")
        settle()
        assertTrue(h.statuses.last().startsWith("José lost connection"))
        h.socket.drop()
        settle()
        settle(REJOIN_RETRY_MS)
        assertEquals(2, h.sockets.size)
        assertEquals(mapOf(ME to "Asha"), h.state.names) // our own needs no telling
    }

    @Test
    fun `we go by our name at our own table before the server tells anyone's`() = runTest {
        for (typed in listOf("Asha", "عائشة", "മീര")) {
            val h = harness()
            h.session.createTable(typed)
            settle(CONNECT_BEAT_MS)
            assertEquals(typed, memberDisplayName(h.session.email, names = h.state.names))
            h.socket.receive("room-created")
            settle()
            assertEquals(GamePhase.LOBBY, h.state.phase)
            assertEquals(typed, memberDisplayName(h.session.email, h.state.members, h.state.names))
        }
    }

    @Test
    fun `we go by a new name as soon as it is given, and then as the server has it`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        h.socket.receive("(name-set \"Asha\")")
        settle()
        h.session.createTable("Zoë \u202E Ann")
        assertEquals("Zoë \u202E Ann", h.state.names[ME])
        h.socket.receive("(name-set \"Zoë Ann\")", "room-created")
        settle()
        assertEquals("Zoë Ann", memberDisplayName(ME, h.state.members, h.state.names))

        val nameless = harness()
        nameless.session.createTable("Guest")
        settle(CONNECT_BEAT_MS)
        assertEquals("Player", memberDisplayName(nameless.session.email, names = nameless.state.names))
    }
}

private const val HAND_RESULT =
    "(hand-result ((hand . 1) (bidder . 0) (bid . 16) (made . #t) (delta . 1) (evens . 1) (odds . 0) (target . 6)))"
