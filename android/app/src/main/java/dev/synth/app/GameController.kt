package dev.synth.app

import dev.synth.core.TableState
import dev.synth.core.TableStatus
import dev.synth.core.checkTable
import dev.synth.core.unavailableNote
import kotlinx.coroutines.Job
import kotlinx.coroutines.launch
import android.content.Context
import android.database.ContentObserver
import android.os.Handler
import android.os.Looper
import android.os.SystemClock
import android.provider.Settings
import android.util.Log
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateListOf
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.setValue
import dev.synth.core.AbandonChoice
import dev.synth.core.ArrangementPreset
import dev.synth.core.BidValue
import dev.synth.core.CardModel
import dev.synth.core.GameAction
import dev.synth.core.GameModel
import dev.synth.core.GamePacing
import dev.synth.core.GamePacingProfile
import dev.synth.core.GamePhase
import dev.synth.core.GameSession
import dev.synth.core.LeaderboardRow
import dev.synth.core.Narrator
import dev.synth.core.StandingsData
import dev.synth.core.StandingsRow
import dev.synth.core.StandingsWindow
import dev.synth.core.StandingsYou
import dev.synth.core.MatchSide
import dev.synth.core.PendingRequest
import dev.synth.core.PlayerIndex
import dev.synth.core.SessionCallbacks
import dev.synth.core.SessionPlace
import dev.synth.core.Suit
import dev.synth.core.actingHostEmail
import dev.synth.core.arrangedCardIds
import dev.synth.core.canExposeTrump
import dev.synth.core.gameReducer
import dev.synth.core.isLegalPlay
import dev.synth.core.isMatchDecided
import dev.synth.core.isRealName
import dev.synth.core.countHumanMembers
import dev.synth.core.matchPointsEarned
import dev.synth.core.memberDisplayName
import dev.synth.core.spokenEmote
import dev.synth.core.unplayableReason
import dev.synth.app.ui.glyph
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.SupervisorJob

private val SUIT_MARKS = Regex("[♠♥♦♣]\uFE0E? ?")

/** A short table message, such as "You take 4". */
const val TRUMP_REVEAL_MS = 2_300L
// How long "Time's up" stays on the table, saying what the server did for us.
const val TIMED_OUT_MS = 2_600L
private const val TIMES_UP = "Time's up"
// How long the note about an invite opened mid-game stays.
const val INVITE_NOTE_MS = 6_000L
// Longer than a connection attempt takes to give up (HANDSHAKE_MS).
const val STANDINGS_WAIT_MS = 15_000L
// The last seconds of our turn show beside "Your turn"; before then the clock stays out of the way.
// The countdown to a deal the server will do itself starts to show at the same point.
const val TURN_CLOCK_SECONDS = 10

data class TableMoment(val title: String, val detail: String = "")
data class BidNote(val seat: Int, val text: String)
data class EmoteNote(val seat: Int, val glyph: String, val key: Long)
data class TrumpReveal(val suit: Suit, val shownBy: String)
data class TrickWin(val seat: Int, val key: Long)

/**
 * Owns the session and the model, as GameState.ts does on the web: every action updates the model, then
 * the Compose screens (through state) and the native table (through commands). The server decides
 * everything; this only presents it. Lives on the main thread.
 */
class GameController(context: Context) : SessionCallbacks {
    private val app = context.applicationContext
    private val store = PrefsStore(context)
    private val handler = Handler(Looper.getMainLooper())
    private val scope = CoroutineScope(SupervisorJob() + Dispatchers.Main.immediate)
    private val gamePacing = GamePacing(reducedMotion = { reduceMotion })

    var serverUrl: String = BuildConfig.SERVER_URL
        private set
    private var session: GameSession = newSession()

    private var current = GameModel()

    // What the screens read.
    var uiModel by mutableStateOf(GameModel())
        private set
    var statusText by mutableStateOf("")
        private set
    // When the last search-status arrived, on the uptime clock: the search screen counts down from it.
    var searchHeardAt by mutableStateOf(0L)
        private set
    var standings by mutableStateOf<StandingsData?>(null)
        private set
    var standingsWindow by mutableStateOf(StandingsWindow.WEEK)
        private set
    var standingsLoading by mutableStateOf(false)
        private set
    // The server couldn't be reached for the open Standings: the screen says so and offers to try again.
    var standingsFailed by mutableStateOf(false)
        private set
    private var standingsOpen = false
    private val standingsCache = mutableMapOf<StandingsWindow, StandingsData>()
    private var prefetchAllPending = false
    // A newer version on the Play Store (AppUpdates), shown on the start screen until updated.
    var updateOffer by mutableStateOf(UpdateOffer.NONE)
    var startUpdate: (() -> Unit)? = null
    var finishUpdate: (() -> Unit)? = null
    // On the way back to a match or a waiting table after losing the connection.
    var returningTo by mutableStateOf<SessionPlace?>(null)
        private set
    // Another device is playing as us: where we were, until the player asks for the seat back or it's over.
    var playingElsewhere by mutableStateOf<SessionPlace?>(null)
        private set
    var updateRequiredVersion by mutableStateOf<Int?>(null)
        private set
    var abandonedName by mutableStateOf<String?>(null)
        private set
    var moment by mutableStateOf<TableMoment?>(null)
    var playHint by mutableStateOf<String?>(null)
        private set
    private var playHintClear: Runnable? = null
    private var raiseHintShown = false
    var matchStandings by mutableStateOf<StandingsData?>(null)
        private set
    var lastMatchEarnedPts by mutableStateOf(0)
        private set

    // When our bid, trump or card is due (System.currentTimeMillis()): the last seconds show beside the words
    // that say it's our turn.
    var turnDeadline by mutableStateOf<Long?>(null)
        private set
    // When the server deals the next hand itself. It can come before the result shows.
    var dealDeadline by mutableStateOf<Long?>(null)
        private set
    // Our time ran out, and the bid, trump or card the server picks for us is on its way.
    private var playedForUs = false
    var muted by mutableStateOf(store.muted)
        private set
    // An invite link's table: offered to join once the server says it has a seat free. While the server is
    // asked, the button waits; a table that can't be joined shows tableNote in its place.
    var joinTarget by mutableStateOf<String?>(null)
    var joinStatus by mutableStateOf<TableStatus?>(null)
        private set
    var joinChecking by mutableStateOf(false)
        private set
    var tableNote by mutableStateOf<String?>(null)
        private set
    private var joinCheck: Job? = null
    // An invite opened while a match may be coming back: offered only if it doesn't.
    private var heldInvite: String? = null
    // Why an invite opened in the middle of a game goes nowhere, shown over whatever is on screen.
    var inviteNote by mutableStateOf<String?>(null)
        private set
    val bidNotes = mutableStateListOf<BidNote>()
    val emotes = mutableStateListOf<EmoteNote>()
    var arrangement by mutableStateOf<ArrangementPreset?>(null)
        private set
    // The verdict of the hand just finished, for the between-hands panel. Null until it arrives.
    var handResult by mutableStateOf<GameAction.HandResult?>(null)
        private set
    // How many hands the finished match took, as the server counted them.
    var matchHands by mutableStateOf<Int?>(null)
        private set
    // The phone's own "Remove animations", which our switch can't override.
    var phoneRemovesMotion by mutableStateOf(phoneRemovesMotion(context))
        private set
    // Ours or the phone's: what the screens, the pacing and the native table all go by.
    var reduceMotion by mutableStateOf(store.reduceMotion || phoneRemovesMotion)
        private set
    // The dealer is shuffling a match's first hand: the table shows, though the deal hasn't landed yet.
    var shuffling by mutableStateOf(false)
        private set
    // The native table holds the 16 the dealer set aside for the second packets.
    private var deckWaiting = false
    var diagnostics by mutableStateOf(store.diagnostics)
        private set
    // Each finished hand, for diagnostics (GameActivity).
    var onHandFinished: (() -> Unit)? = null
    // Each completed match, for Play's in-app review flow (AppReviews).
    var onMatchFinished: ((won: Boolean) -> Unit)? = null
    var requestReview: (() -> Unit)? = null
    // The hand as it lies on the table, left to right, for a screen reader.
    var handOrder by mutableStateOf<List<CardModel>>(emptyList())
        private set
    // Reads out, when a screen reader is on (GameActivity). Everyone else sees the same on the table.
    var onSay: ((String) -> Unit)? = null
    private val narrator = Narrator()
    // A short vibration each time this ticks.
    var thumps by mutableStateOf(0)
        private set
    var trumpReveal by mutableStateOf<TrumpReveal?>(null)
        private set
    var trickWin by mutableStateOf<TrickWin?>(null)
        private set
    private var dealOrder: List<String> = emptyList()
    private var trickKey = 0L
    private var emoteKey = 0L

    var savedPlayerName by mutableStateOf(
        store.playerName?.trim()?.takeIf(::isRealName).orEmpty()
    )
        private set
    val playerName: String get() = savedPlayerName
    val isUnnamed: Boolean
        get() = !isRealName(savedPlayerName)
    val selfEmail: String get() = session.email

    fun updatePlayerName(name: String) {
        val clean = name.trim()
        savedPlayerName = clean
        if (isRealName(clean)) {
            store.playerName = clean
        }
    }
    val isActingHost: Boolean get() = actingHostEmail(uiModel.members) == session.email
    val canExpose: Boolean get() = canExposeTrump(uiModel)
    val canArrange: Boolean get() = uiModel.hand.size > 1 && uiModel.phase != GamePhase.IDLE

    init {
        val watcher = object : ContentObserver(handler) {
            override fun onChange(selfChange: Boolean) {
                phoneRemovesMotion = phoneRemovesMotion(app)
                updateMotion()
            }
        }
        app.contentResolver.registerContentObserver(Settings.Global.getUriFor(Settings.Global.ANIMATOR_DURATION_SCALE), false, watcher)
        TableBridge.onPlay = { token -> playToken(token) }
        TableBridge.onUnplayable = {
            unplayableReason(uiModel)?.let { why ->
                showPlayHint(why)
                thump()
            }
        }
        TableBridge.onRaise = {
            if (!raiseHintShown && uiModel.handNumber <= 1 && uiModel.tricks + uiModel.theirTricks == 0) {
                raiseHintShown = true
                showPlayHint("Tap again to play", 2_000L)
            }
        }
    }

    /** Out loud, for a screen reader only. */
    fun say(words: String) {
        val spoken = words.replace(SUIT_MARKS, "").trim()
        if (spoken.isNotEmpty()) onSay?.invoke(spoken)
    }

    fun showPlayHint(message: String, durationMs: Long = 1_600L) {
        say(message)
        playHintClear?.let(handler::removeCallbacks)
        playHint = message
        val clear = Runnable {
            if (playHint == message) playHint = null
        }
        playHintClear = clear
        handler.postDelayed(clear, durationMs)
    }

    fun clearPlayHint() {
        playHintClear?.let(handler::removeCallbacks)
        playHintClear = null
        playHint = null
    }

    private fun newSession() = GameSession(this, OkHttpSocketFactory(), store, serverUrl, scope)
    private val tableCheckSockets = OkHttpSocketFactory()

    /** The test machine's server, for debug builds. */
    fun useServer(url: String) {
        if (url == serverUrl) return
        session.destroy()
        standingsCache.clear()
        prefetchAllPending = false
        serverUrl = url
        session = newSession()
    }

    /** The app came up: back to a running match if there was one, else warm standings quietly. */
    fun start() {
        command("mute ${if (muted) 1 else 0}")
        if (playingElsewhere != null) return
        val match = session.storedActiveMatch()
        val lobby = session.storedLobby()
        if (match != null && current.phase == GamePhase.IDLE) {
            session.rejoinMatch(match.name, match.email)
        } else if (lobby != null && current.phase == GamePhase.IDLE) {
            session.returnToTable(playerName, lobby.email, lobby.room)
        } else if (current.phase == GamePhase.IDLE) {
            prefetchAllPending = true
            session.warmStandings(playerName, StandingsWindow.WEEK)
        }
    }

    /** The native table is new (or newly listening): tell it everything. */
    fun resync() {
        command("mute ${if (muted) 1 else 0}")
        sendPacing()
        command(cutout)
        command("reset")
        // a new native table has no set-aside deck to deal the second packets from
        deckWaiting = false
        if (current.hand.isNotEmpty()) command("hand " + current.hand.joinToString(" ", transform = ::token))
        current.playedCards.forEach { command("place ${it.playerIndex} ${token(it.card)}") }
        current.activePlayer?.let { command("active $it") }
        handOrder = current.hand
        sendArrangement()
        sendLegal()
    }

    /** The app is on screen again: whatever happened meanwhile, the table shows how things stand now. */
    fun tableBack() {
        TableBridge.away = false
        resync()
    }

    fun foreground() = session.nudge()

    // What the screens can ask for.
    fun createTable(name: String, target: Int) { click(); dismissJoin(); syncSavedName(name); session.createTable(name, target) }
    fun playOnline(name: String) { click(); dismissJoin(); syncSavedName(name); session.findMatch(name) }
    fun cancelSearch() { click(); session.cancelSearch() }
    fun playBotsNow() { click(); session.playBotsNow() }
    fun joinByLink(name: String, room: String) {
        click()
        joinTarget = null
        tableNote = null
        syncSavedName(name)
        session.joinByLink(name, room)
    }

    private fun syncSavedName(name: String) {
        val clean = name.trim()
        if (isRealName(clean)) {
            savedPlayerName = clean
            store.playerName = clean
        }
    }

    fun claimPlayerName(name: String, refreshStandings: Boolean) {
        val clean = name.trim()
        if (!isRealName(clean)) return
        click()
        store.playerName = clean
        savedPlayerName = clean
        standingsCache.clear()
        if (refreshStandings) {
            showStandings(clean, standingsWindow)
        } else {
            standingsOpen = false
            session.claimName(clean)
        }
    }

    /**
     * An invite link opened the app: ask about its table before offering to join it. In the middle of a game it
     * only gets a note, since leaving a match for it would cost three others theirs.
     */
    fun offerJoin(room: String) {
        val phase = current.phase
        if (phase == GamePhase.FINISHED) {
            session.goHome()
        } else if (phase != GamePhase.IDLE && phase != GamePhase.CONNECTING) {
            showInviteNote(phase)
            return
        } else if (session.storedActiveMatch() != null || session.storedLobby() != null) {
            heldInvite = room
            return
        } else if (phase == GamePhase.CONNECTING) {
            showInviteNote(phase)
            return
        }
        joinTarget = room
        joinStatus = null
        tableNote = null
        joinChecking = true
        explainTable(room, refused = false)
    }

    // The match or table an invite waited for came back, or didn't.
    private fun settleHeldInvite() {
        val room = heldInvite ?: return
        val phase = current.phase
        if (phase == GamePhase.IDLE && session.storedActiveMatch() == null && session.storedLobby() == null) {
            heldInvite = null
            handler.post { offerJoin(room) }
        } else if (phase != GamePhase.IDLE && phase != GamePhase.CONNECTING) {
            heldInvite = null
            if (room != current.roomName) showInviteNote(phase)
        }
    }

    private fun showInviteNote(phase: GamePhase) {
        val note = when (phase) {
            GamePhase.LOBBY, GamePhase.CONNECTING -> "You're already at a table. Leave it, then open the invite again."
            GamePhase.SEARCHING -> "You're already finding players. Cancel, then open the invite again."
            else -> "You're in a match. Open the invite again when it's over."
        }
        inviteNote = note
        say(note)
        handler.postDelayed({ if (inviteNote === note) inviteNote = null }, INVITE_NOTE_MS)
    }

    fun dismissJoin() {
        heldInvite = null
        joinCheck?.cancel()
        joinChecking = false
        joinTarget = null
        tableNote = null
    }

    // A table with a seat free gets its join button (back); any other says why not. refused: a join was just
    // turned away, so a server that can't say means the table is gone.
    private fun explainTable(room: String, refused: Boolean) {
        joinCheck?.cancel()
        joinCheck = scope.launch {
            val status = checkTable(tableCheckSockets, serverUrl, room)
            joinChecking = false
            when {
                status?.state == TableState.OPEN -> { joinTarget = room; joinStatus = status; tableNote = null }
                status != null -> { joinTarget = null; tableNote = unavailableNote(room, status.state) }
                refused -> { joinTarget = null; tableNote = unavailableNote(room, TableState.GONE) }
                else -> joinStatus = null
            }
            tableNote?.let(::say)
        }
    }

    override fun joinRefused(roomName: String) {
        // the note below says it better than the status line
        statusText = ""
        joinChecking = true
        joinTarget = roomName
        explainTable(roomName, refused = true)
    }
    fun showStandings(name: String, window: StandingsWindow = StandingsWindow.WEEK) {
        click()
        standingsOpen = true
        standingsWindow = window
        syncSavedName(name)
        standingsFailed = false
        val cached = standingsCache[window]
        if (cached != null) {
            standings = cached
            standingsLoading = false
        } else {
            standingsLoading = true
        }
        handler.removeCallbacks(standingsTimeout)
        handler.postDelayed(standingsTimeout, STANDINGS_WAIT_MS)
        session.showStandings(name, window)
    }
    private val standingsTimeout = Runnable { failStandings() }
    private fun failStandings() {
        if (!standingsOpen || !standingsLoading) return
        standingsLoading = false
        standingsFailed = true
    }
    fun closeStandings() {
        click()
        standingsOpen = false
        standings = null
        standingsLoading = false
        standingsFailed = false
        standingsWindow = StandingsWindow.WEEK
        // Keep the warmed socket and standingsCache alive so reopening Standings or starting a match is instant.
    }
    fun addBot(seat: Int? = null) { click(); session.addBot(seat) }
    fun startGame() { click(); session.startGame() }
    fun leaveTable() { click(); session.leaveRoom() }
    fun leaveMatch() { click(); session.leaveMatch() }
    fun kick(member: String) { click(); session.kick(member) }
    fun bid(value: Int) { click(); session.bid(value) }
    fun pass() { click(); session.pass() }
    fun chooseTrump(suit: Suit) { click(); session.chooseTrump(suit) }
    fun exposeTrump() { click(); session.exposeTrump() }
    fun nextHand() { click(); session.nextHand() }
    fun resolveAbandon(choice: AbandonChoice) { click(); abandonedName = null; session.resolveAbandon(choice) }
    fun stopReturning() { click(); session.stopReturning() }
    fun playHere() {
        val place = playingElsewhere ?: return
        click()
        playingElsewhere = null
        session.playHere(playerName, place)
    }
    fun sendEmote(id: String) { session.sendEmote(id) }
    fun goHome() { click(); statusText = ""; session.goHome() }
    fun playAgain() {
        click()
        statusText = ""
        session.goHome()
        tableNote = null
        session.findMatch(playerName)
    }
    fun displayName(member: String): String = memberDisplayName(member, names = current.names)

    fun thump() { thumps++ }

    fun toggleReduceMotion() {
        store.reduceMotion = !store.reduceMotion
        updateMotion()
    }

    private fun updateMotion() {
        reduceMotion = store.reduceMotion || phoneRemovesMotion
        sendPacing()
    }

    fun toggleDiagnostics() {
        diagnostics = !diagnostics
        store.diagnostics = diagnostics
        CrashReports.follow(app, diagnostics)
    }

    /** How fast cards move, which a report notes beside the frame rate. */
    val cardTravelMs: Long get() = gamePacing.profile().cardTravelMs

    fun toggleMute() {
        muted = !muted
        store.muted = muted
        command("mute ${if (muted) 1 else 0}")
    }

    fun arrange(preset: ArrangementPreset) {
        click()
        arrangement = preset
        sendArrangement()
    }

    private fun sendArrangement() {
        val preset = arrangement ?: return
        val ids = arrangedCardIds(current.hand, preset, current.trumpSuit, dealOrder)
        val byId = current.hand.associateBy { it.id }
        handOrder = ids.mapNotNull { byId[it] }
        command("order " + handOrder.joinToString(" ", transform = ::token))
    }

    private fun click() = command("sound click")

    /** From a screen reader, whose presses don't reach the table itself. */
    fun playCard(card: CardModel) = session.playCard(card)

    private fun playToken(token: String) {
        val card = current.hand.firstOrNull { token(it) == token } ?: return
        session.playCard(card)
    }

    // SessionCallbacks
    override fun getModel(): GameModel = current
    override fun getPacing(): GamePacingProfile = gamePacing.profile()
    override fun status(text: String) {
        val menus = current.phase == GamePhase.IDLE || current.phase == GamePhase.LOBBY
        if (menus && text != statusText) say(text)
        statusText = text
    }

    // The dealer's shuffle, cut and packets, before our cards show. Only live deals come here, so a rejoin never
    // replays it. Returns how long the session holds the cards back.
    override fun presentDeal(firstBidder: PlayerIndex, firstPacket: Boolean): Long {
        val pacing = getPacing()
        if (pacing.reducedMotion || pacing.shuffleMs + pacing.dealRoundMs == 0L) {
            deckWaiting = false
            return 0
        }
        if (!firstPacket) {
            if (!deckWaiting) return 0
            deckWaiting = false
            command("dealround $firstBidder ${pacing.dealRoundMs}")
            return pacing.dealRoundMs
        }
        // a new hand: the last one's table goes, and the table comes up for the shuffle
        command("reset")
        shuffling = true
        deckWaiting = true
        command("sound deal")
        command("shuffle $firstBidder ${pacing.shuffleMs} ${pacing.dealRoundMs}")
        return pacing.shuffleMs + pacing.dealRoundMs
    }
    override fun seatAbandoned(name: String) {
        // Every clock stands still for the vote, and the server says how long is left after it.
        turnDeadline = null
        dealDeadline = null
        abandonedName = name
    }
    override fun seatResolved() { abandonedName = null }
    override fun standings(data: StandingsData) {
        standingsCache[data.window] = data
        if (uiModel.phase == GamePhase.FINISHED && data.window == StandingsWindow.WEEK) {
            matchStandings = data
        }
        if (prefetchAllPending && data.window == StandingsWindow.WEEK) {
            prefetchAllPending = false
            // Warm All Time over the same already-open socket so tab switching is instant too.
            session.requestStandings(StandingsWindow.ALL)
        }
        if (!standingsOpen) return
        if (data.window == standingsWindow) {
            standings = data
            standingsLoading = false
            standingsFailed = false
        }
    }
    override fun leaderboard(rows: List<LeaderboardRow>) {
        standings = StandingsData(
            window = standingsWindow,
            you = StandingsYou(0, playerName.ifBlank { "Player" }, playerName.isNotBlank(), 0, 0, 0, 0, 0),
            rows = rows.mapIndexed { index, row ->
                StandingsRow(index + 1, row.name, row.won, row.played, row.won, 0, false)
            },
        )
        standingsLoading = false
    }
    override fun reconnecting(to: SessionPlace?) { returningTo = to }
    override fun replaced(place: SessionPlace) { playingElsewhere = place }
    override fun connectFailed(reason: String) { Log.w("synth", "no connection: $reason") }
    override fun updateRequired(minVersion: Int) { updateRequiredVersion = minVersion }

    override fun turnTimer(seat: PlayerIndex, deadline: Long) {
        turnDeadline = if (seat == 0) deadline else null
    }

    override fun dealTimer(deadline: Long) { dealDeadline = deadline }

    override fun timedOut(seat: PlayerIndex) {
        if (seat == 0) playedForUs = true
    }

    override fun dealtForUs() = sayDoneForUs("The next hand is dealt")

    override fun cardReturned(reason: String) = showPlayHint(reason, 2_600)

    // Said once what the server did for us shows.
    private fun sayDoneForUs(what: String) {
        playedForUs = false
        showMoment(TableMoment(TIMES_UP, what), TIMED_OUT_MS)
        say("$TIMES_UP. $what.")
    }

    override fun emote(seat: PlayerIndex, emote: String) {
        command("sound emote")
        if (seat != 0) say("${seatName(seat)}: ${spokenEmote(emote)}.")
        val note = EmoteNote(seat, emote, emoteKey++)
        // A seat shows one at a time: a new one takes the old one's place rather than landing on it.
        emotes.removeAll { it.seat == seat }
        emotes.add(note)
        handler.postDelayed({ emotes.remove(note) }, 2_400)
    }

    override fun dispatch(action: GameAction) {
        val before = current
        current = gameReducer(current, action)
        uiModel = current
        // A new card goes at the end, as the table deals it.
        handOrder = handOrder.filter { it in current.hand } + current.hand.filter { it !in handOrder }
        present(action, before)
        narrator.tell(action, before, current)?.let(::say)
        settleHeldInvite()
    }

    private fun forgetClocks() {
        turnDeadline = null
        dealDeadline = null
        playedForUs = false
    }

    private fun clearMoments() {
        moment = null
        trumpReveal = null
        trickWin = null
    }

    private fun present(action: GameAction, before: GameModel) {
        when (action) {
            is GameAction.PhaseChanged -> {
                if (action.phase == GamePhase.IDLE) {
                    forgetClocks()
                    failStandings()  // the connection it waited on is gone
                    command("reset")
                    abandonedName = null
                    bidNotes.clear()
                    arrangement = null
                    clearMoments()
                    handResult = null
                    matchHands = null
                    matchStandings = null
                    lastMatchEarnedPts = 0
                }
            }
            is GameAction.RoomLeft -> {
                command("reset")
                shuffling = false
                deckWaiting = false
                abandonedName = null
                bidNotes.clear()
                arrangement = null
                clearMoments()
                handResult = null
                matchHands = null
                matchStandings = null
                lastMatchEarnedPts = 0
                forgetClocks()
                clearPlayHint()
            }
            // A crash report mustn't hold any of them.
            is GameAction.NamesChanged -> CrashReports.names = (CrashReports.names + action.names.values.filter(::isRealName)).distinct().takeLast(40)
            is GameAction.SearchStarted, is GameAction.SearchUpdated -> searchHeardAt = SystemClock.uptimeMillis()
            is GameAction.HandDealt -> {
                shuffling = false
                val first = current.hand.size == action.cards.size
                if (first) {
                    command("reset")
                    bidNotes.clear()
                    arrangement = null
                }
                sendPacing()
                command("sound deal")
                command("deal " + action.cards.joinToString(" ", transform = ::token))
                if (current.hand.size == 8) dealOrder = current.hand.map { it.id }
            }
            is GameAction.CardPlayed -> {
                if (action.playerIndex == 0) clearPlayHint()
                // The auction is over once cards are down, and its seals would lie on top of them.
                bidNotes.clear()
                command("play ${action.playerIndex} ${token(action.card)}")
                if (action.playerIndex == 0 && playedForUs) sayDoneForUs("A card was played for you")
                // The sound and the vibration belong to the landing.
                handler.postDelayed({
                    command("sound card")
                    if (action.playerIndex == 0) thump()
                }, getPacing().cardTravelMs.toLong())
            }
            is GameAction.ActivePlayerChanged -> {
                command("active ${action.playerIndex ?: -1}")
                // Their last call is stale now, and that place shows that it's their turn.
                bidNotes.removeAll { it.seat == action.playerIndex && it.seat != 0 }
            }
            is GameAction.BidPlaced -> {
                command("sound bid")
                bidNotes.removeAll { it.seat == action.playerIndex }
                bidNotes.add(BidNote(action.playerIndex, if (action.bid is BidValue.Amount) "${(action.bid as BidValue.Amount).value}" else "Pass"))
                if (action.playerIndex == 0 && playedForUs) {
                    sayDoneForUs((action.bid as? BidValue.Amount)?.let { "You opened the bidding at ${it.value}" } ?: "You passed")
                }
            }
            // This comes right after the trump, and mustn't cover the note that it was chosen for us.
            is GameAction.BidWon -> if (moment?.title != TIMES_UP) showMoment(
                TableMoment((if (action.playerIndex == 0) "You" else seatName(action.playerIndex)) + " won the bid at ${action.bid}"),
                2_000,
            )
            is GameAction.TrumpSet -> {
                val suit = action.suit
                if (playedForUs && suit != null && !action.exposed) {
                    sayDoneForUs("${suit.id.replaceFirstChar(Char::uppercase)} ${suit.glyph} is trump, chosen for you")
                }
            }
            is GameAction.TrumpRevealed -> {
                command("sound trump")
                val reveal = TrumpReveal(action.suit, if (action.playerIndex == 0) "Shown by you" else "Shown by ${seatName(action.playerIndex)}")
                trumpReveal = reveal
                handler.postDelayed({ if (trumpReveal === reveal) trumpReveal = null }, TRUMP_REVEAL_MS)
            }
            is GameAction.RequestReceived -> {
                command("sound turn")
                statusText = when (action.request) {
                    is PendingRequest.Trump -> ""
                    is PendingRequest.Play -> "Your turn"
                    else -> statusText
                }
                sendLegal()
            }
            is GameAction.RequestCleared -> {
                turnDeadline = null
                sendLegal()
            }
            is GameAction.TrickCleared -> {
                command("clear")
                moment = null
            }
            is GameAction.TrickEnded -> {
                statusText = ""
                val winner = action.winner
                if (winner != null) {
                    val taker = if (winner == 0) "You take" else "${seatName(winner)} takes"
                    showMoment(TableMoment("$taker ${action.points}"), getPacing().trickResolveMs.toLong())
                    trickWin = TrickWin(winner, trickKey++)
                    handler.postDelayed({ command("sound sweep") }, getPacing().winnerRevealMs.toLong())
                }
                command("trick ${winner ?: -1}")
            }
            is GameAction.HandResult -> {
                standingsCache.clear()
                onHandFinished?.invoke()
                handResult = action
                clearPlayHint()
                val wonHand = action.made == (action.bidder % 2 == 0)
                if (!isMatchDecided(current.matchUs, current.matchThem, current.matchTarget)) {
                    command(if (wonHand) "sound win" else "sound lose")
                }
            }
            is GameAction.HandReset -> {
                // not turnDeadline: the first bidder's clock may have come already
                dealDeadline = null
                playedForUs = false
                handResult = null
                clearMoments()
                command("reset")
                bidNotes.clear()
                arrangement = null
            }
            is GameAction.MatchOver -> {
                standingsCache.clear()
                clearMoments()
                clearPlayHint()
                command("clear")
                matchHands = action.hands
                val won = action.winner == MatchSide.US
                val humans = countHumanMembers(current.members)
                // 0, which shows nothing, when the server can't say: the standings below still have the total.
                lastMatchEarnedPts = current.handsWon?.let { matchPointsEarned(won, it, current.matchTarget, humans) } ?: 0
                matchStandings = null
                session.requestStandings(StandingsWindow.WEEK)
                command(if (won) "sound fanfare_win" else "sound fanfare_lose")
                onMatchFinished?.invoke(won)
            }
            is GameAction.SnapshotRestored -> {
                handResult = null
                forgetClocks()
                clearMoments()
                resync()
            }
            else -> Unit
        }
    }

    private fun showMoment(value: TableMoment, milliseconds: Long) {
        moment = value
        handler.postDelayed({ if (moment === value) moment = null }, milliseconds)
    }

    private var cutout = "cutout 0 0"

    /** What the camera's cutout takes, in dp: the table keeps its seats clear of it, and of the score it pushes down. */
    fun keepClearOfCutout(aboveScore: Float, beside: Float) {
        cutout = "cutout $aboveScore $beside"
        command(cutout)
    }

    private fun sendPacing() {
        val p = getPacing()
        command("pacing ${p.cardTravelMs} ${p.winnerRevealMs} ${p.cardCollectMs} ${p.dealCardStaggerMs}")
        command("motion ${if (p.reducedMotion) 0 else 1}")
    }

    private fun sendLegal() {
        val legal = if (current.pendingRequest is PendingRequest.Play) current.hand.filter { isLegalPlay(current, it) } else emptyList()
        command("legal " + legal.joinToString(" ", transform = ::token))
    }

    private fun seatName(seat: Int): String = current.seatNames?.getOrNull(seat) ?: "Seat $seat"
    private fun token(card: CardModel): String = "${card.suit.id}-${card.rank.id}"
    private fun command(line: String) = TableBridge.command(line)

    // For the debug bridge.
    fun dropSocket() = session.dropConnection()

    fun logState() {
        val m = current
        Log.i("synth", "state phase=${m.phase.name} room=${m.roomName} members=${m.members.size} hand=${m.hand.size} " +
            "played=${m.playedCards.size} active=${m.activePlayer} pending=${m.pendingRequest?.javaClass?.simpleName} " +
            "minBid=${(m.pendingRequest as? PendingRequest.Bid)?.minBid} updateRequired=$updateRequiredVersion " +
            "match=${m.matchUs}-${m.matchThem} winner=${m.matchWinner} online=${m.online} found=${m.search?.found} seats=${m.seatMembers?.joinToString(",")} " +
            "reconnecting=${returningTo != null} elsewhere=$playingElsewhere status='$statusText'")
    }
}

/** Accessibility's "Remove animations" sets every animation scale to 0. */
private fun phoneRemovesMotion(context: Context): Boolean =
    Settings.Global.getFloat(context.contentResolver, Settings.Global.ANIMATOR_DURATION_SCALE, 1f) == 0f
