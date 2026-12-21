package dev.synth.core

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
}

private class Harness(scope: CoroutineScope) : SessionCallbacks {
    override fun presentDeal(firstBidder: PlayerIndex, firstPacket: Boolean): Long {
        dealsPresented.add(firstBidder to firstPacket)
        return dealHold
    }

    val sockets = mutableListOf<FakeSocket>()
    val connectUrls = mutableListOf<String>()
    var failConnects = 0
    var connectGate: CompletableDeferred<Unit>? = null
    val store = FakeStore()

    var state = initialGameModel
    val actions = mutableListOf<GameAction>()
    val statuses = mutableListOf<String>()
    val emotes = mutableListOf<Pair<Int, String>>()
    val abandoned = mutableListOf<String>()
    var resolved = 0
    val boards = mutableListOf<List<LeaderboardRow>>()
    val standingsList = mutableListOf<StandingsData>()
    val reconnectStates = mutableListOf<Boolean>()
    val updates = mutableListOf<Int>()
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
    override fun leaderboard(rows: List<LeaderboardRow>) { boards.add(rows) }
    override fun standings(data: StandingsData) { standingsList.add(data) }
    override fun reconnecting(active: Boolean) { reconnectStates.add(active) }
    override fun updateRequired(minVersion: Int) { updates.add(minVersion) }
}

private const val ME = "asha-abc123@game.local"
private const val HELLO = "(client-hello \"android\" 2)"
private const val CONNECT = "(connect-user \"$ME\" \"none\" \"key1\")"
private const val FIND = "(find-match \"$ME\")"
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
        assertEquals(listOf(HELLO, CONNECT), h.socket.sent)
        // the beat passes with no reply at all, as with an old server
        settle(CONNECT_BEAT_MS)
        assertEquals(listOf(HELLO, CONNECT, FIND), h.socket.sent)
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
        h.socket.receive("(protocol-ok 1)")
        settle(CONNECT_BEAT_MS)
        assertEquals(before, h.actions)
        assertEquals(listOf(HELLO, CONNECT, "(make-room \"$ME\" \"Asha's table #t4g\" 6)"), h.socket.sent)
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
        assertEquals("Asha B!", h.session.storedPlayerName())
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
        assertEquals(listOf("asha", "Tara", "Arjun", "Mira"), h.state.seatNames)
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
        assertEquals(initialGameModel, h.state)
        // bots-now and a second cancel go nowhere once we stopped
        val sent = h.socket.sent.size
        h.session.playBotsNow()
        h.session.cancelSearch()
        assertEquals(sent, h.socket.sent.size)
        h.socket.receive("search-cancelled", "(search-status ((found . 1) (names) (seconds-left . 4)))")
        settle()
        assertEquals(initialGameModel, h.state)

        // and the same connection searches again
        h.session.findMatch("Asha")
        assertEquals(1, h.sockets.size)
        assertEquals(FIND, h.socket.sent.last())
        assertEquals(GamePhase.SEARCHING, h.state.phase)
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
    fun `a renamed player searches on a fresh connection`() = runTest {
        val h = harness()
        h.session.showStandings("Asha")
        settle(CONNECT_BEAT_MS)
        h.session.findMatch("Birju")
        settle(CONNECT_BEAT_MS)
        assertEquals(2, h.sockets.size)
        assertTrue(h.sockets[0].closed)
        assertEquals("Birju", h.session.displayName)
        assertEquals("(find-match \"birju-abc123@game.local\")", h.socket.sent.last())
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
        // renaming on the home screen reconnects with the new name
        h.session.showStandings("Kabir", StandingsWindow.WEEK)
        settle(CONNECT_BEAT_MS)
        assertEquals(2, h.sockets.size)
        assertEquals("(get-standings \"kabir-abc123@game.local\" week)", h.socket.sent.last())
        // claiming a name over an active socket persists it and registers it with the server
        h.session.claimName("Meera")
        assertEquals("Meera", h.store.playerName)
        assertEquals("(get-standings \"meera-abc123@game.local\" week)", h.socket.sent.last())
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
        assertEquals(0, h.reconnectStates.count { it })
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
        assertEquals(listOf("clubs-J", "hearts-7"), h.session.legalCards())
        assertTrue(h.session.playCardById("clubs-J"))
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
        assertFalse(h.session.playCardById("hearts-7"))
        assertEquals(sent, h.socket.sent.size)

        // void in the suit led, so the call is on offer
        h.socket.receive("(play-card (cards-played #s(card ace 5 spade 1)) (game-state (trump-suit . #f) (first-suit . spade)))")
        settle()
        h.session.exposeTrump()
        assertEquals("(card-played \"$ME\" expose-trump)", h.socket.sent.last())
        h.socket.receive("(play-card (cards-played #s(card ace 5 spade 1)) (game-state (trump-suit . heart) (first-suit . spade)))")
        settle()
        assertEquals(PendingRequest.Play(Suit.SPADES, Suit.HEARTS, mustTrump = true), h.state.pendingRequest)
        assertEquals(listOf("hearts-7"), h.session.legalCards())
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
        assertEquals(listOf(true), h.reconnectStates)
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
        assertEquals(listOf(HELLO, CONNECT), second.sent)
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
        assertEquals(listOf(true, false), h.reconnectStates)
        assertEquals("Reconnected — back at the table.", h.statuses.last())

        // the retrying stops, and the restored session is fully live
        settle(REJOIN_RETRY_MS * 5)
        assertEquals(2, h.sockets.size)
        assertTrue(h.session.playCardById("hearts-7"))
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
        assertEquals(listOf(true, false), h.reconnectStates)
        assertEquals("That match has ended.", h.statuses.last())
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(2, h.sockets.size)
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
        h.failConnects = 1
        h.session.findMatch("Asha")
        settle()
        assertEquals("could not connect to ws://test", h.statuses.last())
        assertEquals(GamePhase.IDLE, h.state.phase)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(1, h.connectUrls.size)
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
        assertEquals(initialGameModel, h.state)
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
        h.session.abandonInterruptedMatch()
        assertNull(h.store.activeMatch)
        assertEquals(listOf(true, false), h.reconnectStates)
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
        h.session.abandonInterruptedMatch()
        assertEquals("(leave-game \"$ME\")", retry.sent.last())
        assertTrue(retry.closed)
        settle(REJOIN_RETRY_MS * 3)
        assertEquals(2, h.sockets.size)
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
        assertEquals(initialGameModel, h.state)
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
        assertEquals(listOf(true, false), h.reconnectStates)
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
        assertEquals(listOf(HELLO, CONNECT), h.socket.sent)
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
}
