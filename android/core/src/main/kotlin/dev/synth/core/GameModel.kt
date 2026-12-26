// Port of app/src/game/GameModel.ts. Keep the two in step.
package dev.synth.core

enum class Suit(val id: String) {
    HEARTS("hearts"), DIAMONDS("diamonds"), CLUBS("clubs"), SPADES("spades"),
}

// Declaration order is trick strength, as in the TS RANKS array.
enum class Rank(val id: String) {
    J("J"), NINE("9"), A("A"), TEN("10"), K("K"), Q("Q"), EIGHT("8"), SEVEN("7"),
}

val SUITS: List<Suit> = Suit.entries
val RANKS: List<Rank> = Rank.entries

// 0 = us (bottom), 1 = right, 2 = top (partner), 3 = left.
typealias PlayerIndex = Int

const val FULL_HAND = 8

data class CardModel(val id: String, val suit: Suit, val rank: Rank)

data class PlayedCardModel(val card: CardModel, val playerIndex: PlayerIndex)

enum class GamePhase(val id: String) {
    IDLE("idle"),
    CONNECTING("connecting"),
    SEARCHING("searching"), // Play online: waiting on the server to form a group
    LOBBY("lobby"),
    BIDDING("bidding"),
    CHOOSING_TRUMP("choosing-trump"),
    PLAYING("playing"),
    HAND_FINISHED("hand-finished"), // between hands: result up, waiting on the host's deal
    FINISHED("finished"), // the whole match is over
}

enum class MatchSide { US, THEM }

// What the server is currently waiting on from us.
sealed interface PendingRequest {
    data class Bid(val minBid: Int) : PendingRequest
    data object Trump : PendingRequest
    data class Play(
        val firstSuit: Suit?,
        val trumpSuit: Suit?,
        // we just called for the exposure, so we must trump if we can
        val mustTrump: Boolean = false,
    ) : PendingRequest
}

// Play online's forming group, as the server last described it.
data class SearchState(
    val found: Int = 1, // humans in the group, including us
    val names: List<String> = emptyList(), // as the server sent them
    val secondsLeft: Int? = null, // null until the first status arrives
    val members: List<String> = emptyList(), // their member ids, same order; empty from older servers
)

data class GameModel(
    val phase: GamePhase = GamePhase.IDLE,
    // What players go by, by member id, as the server told this connection. Bots aren't in it.
    val names: Map<String, String> = emptyMap(),
    val search: SearchState? = null,
    // An online match: the server seated us, so there is no lobby to show.
    val online: Boolean = false,
    // Lobby state. Members are in *server* order (newest joiner first, host last).
    val roomName: String? = null,
    val members: List<String> = emptyList(),
    // Lobby seats in the match's seat order, null for an empty one. Null until the server says.
    val lobbySeats: List<String?>? = null,
    // Members whose connection dropped: the server keeps their seats for a while.
    val lobbyAway: List<String> = emptyList(),
    val isHost: Boolean = false,
    // Public identities by view index (0 = us), fixed once the hand is dealt.
    // The raw member ids stay available so the renderer can resolve avatars
    // without leaking the server's `bot-N` implementation names into the UI.
    val seatMembers: List<String>? = null,
    val seatNames: List<String>? = null,
    // All player indices in the model are *view* indices.
    val hand: List<CardModel> = emptyList(),
    val playedCards: List<PlayedCardModel> = emptyList(),
    val activePlayer: PlayerIndex? = null,
    val score: Int = 0, // our team's card points
    val tricks: Int = 0, // our team's tricks
    val theirScore: Int = 0,
    val theirTricks: Int = 0,
    val currentBid: Int = 16,
    val bidsPlaced: Int = 0, // bids and passes seen this auction
    val highBidder: PlayerIndex? = null, // who holds currentBid, once anyone has bid
    val bidWinner: PlayerIndex? = null,
    val finalBid: Int? = null,
    val trumpSuit: Suit? = null, // known if we chose it or after exposure
    val trumpExposed: Boolean = false,
    val pendingRequest: PendingRequest? = null,
    val points: List<Int>? = null, // by view index, set at hand end
    // Match state — survives between hands, cleared only on RoomLeft.
    val matchUs: Int = 0, // our team's game points
    val matchThem: Int = 0,
    val matchTarget: Int = 6,
    // per-hand swing from our side: +N when our score moved up, −N when
    // theirs did — the match-over panel renders these as chips
    val handResults: List<Int> = emptyList(),
    val handNumber: Int = 1,
    val handsWon: Int? = null, // by our side in this match, as the server counts; null when it can't say
    val matchWinner: MatchSide? = null,
)

sealed interface GameAction {
    data class PhaseChanged(val phase: GamePhase) : GameAction
    data class RoomEntered(
        val roomName: String,
        val members: List<String>,
        val isHost: Boolean,
        val target: Int? = null, // what this table plays to, when known
        val online: Boolean = false, // seated by Play online, not at a table we chose
    ) : GameAction
    data class MembersChanged(
        val members: List<String>,
        val target: Int? = null,
        val seats: List<String?>? = null,
        val away: List<String> = emptyList(),
    ) : GameAction
    data object RoomLeft : GameAction
    data object SearchStarted : GameAction
    data class SearchUpdated(
        val found: Int,
        val names: List<String>,
        val secondsLeft: Int,
        val members: List<String> = emptyList(),
    ) : GameAction
    data object SearchEnded : GameAction
    data class SeatNamesSet(val members: List<String>, val names: List<String>) : GameAction
    data class NamesChanged(val names: Map<String, String>) : GameAction
    data class HandDealt(val cards: List<CardModel>) : GameAction
    data class CardPlayed(val card: CardModel, val playerIndex: PlayerIndex) : GameAction
    data class ActivePlayerChanged(val playerIndex: PlayerIndex?) : GameAction
    data class TrickScored(val scoreDelta: Int, val tricksDelta: Int) : GameAction
    data class BidPlaced(val playerIndex: PlayerIndex, val bid: BidValue) : GameAction
    data class BidWon(val playerIndex: PlayerIndex, val bid: Int) : GameAction
    data class TrumpSet(val suit: Suit?, val exposed: Boolean) : GameAction
    data class TrumpRevealed(val suit: Suit, val playerIndex: PlayerIndex) : GameAction
    data class RequestReceived(val request: PendingRequest) : GameAction
    data object RequestCleared : GameAction
    data object TrickCleared : GameAction
    data class TrickEnded(val winner: PlayerIndex?, val points: Int) : GameAction
    data class HandFinished(val points: List<Int>) : GameAction

    // game points after a hand (already translated to our perspective)
    data class HandResult(
        val bidder: PlayerIndex,
        val bid: Int,
        val made: Boolean,
        val us: Int,
        val them: Int,
        val target: Int,
        val handsWon: Int? = null,
    ) : GameAction

    data object HandReset : GameAction // next hand is being dealt
    data class MatchOver(
        val winner: MatchSide,
        val us: Int,
        val them: Int,
        val hands: Int,
        val handsWon: Int? = null,
    ) : GameAction

    // a reconnect: the session rebuilds the entire model from the server's
    // mid-match snapshot and swaps it in wholesale
    // correction: we never went away, only a card that we laid down wasn't taken
    data class SnapshotRestored(val model: GameModel, val correction: Boolean = false) : GameAction
}

val initialGameModel: GameModel = GameModel()

// A game ends, but the names belong to the connection, which can go on.
private fun cleared(state: GameModel): GameModel = initialGameModel.copy(names = state.names)

fun gameReducer(state: GameModel, action: GameAction): GameModel = when (action) {
    // idle means the session died (socket drop, connect failure, server
    // gone): wipe everything so a stale hand can never leak into a game
    // started later on a fresh session
    is GameAction.PhaseChanged ->
        if (action.phase == GamePhase.IDLE) cleared(state) else state.copy(phase = action.phase)

    is GameAction.RoomEntered -> state.copy(
        phase = GamePhase.LOBBY,
        roomName = action.roomName,
        members = action.members,
        isHost = action.isHost,
        // a fresh table never inherits cards from a previous life
        hand = emptyList(),
        playedCards = emptyList(),
        matchTarget = action.target ?: state.matchTarget,
        handResults = emptyList(),
        handsWon = null,
        search = null,
        online = action.online,
    )

    is GameAction.MembersChanged -> state.copy(
        members = action.members,
        matchTarget = action.target ?: state.matchTarget,
        lobbySeats = action.seats ?: state.lobbySeats,
        lobbyAway = action.away,
    )

    // back to the start screen — also wipes any in-progress game state
    // (hand, trick, scores) so an aborted game leaves nothing behind
    GameAction.RoomLeft -> cleared(state)

    GameAction.SearchStarted -> cleared(state).copy(phase = GamePhase.SEARCHING, search = SearchState())

    // a status that arrives after we stopped searching changes nothing
    is GameAction.SearchUpdated ->
        if (state.phase != GamePhase.SEARCHING) state
        else state.copy(search = SearchState(action.found, action.names, action.secondsLeft, action.members))

    GameAction.SearchEnded -> if (state.phase == GamePhase.SEARCHING) cleared(state) else state

    is GameAction.NamesChanged -> state.copy(
        names = action.names,
        seatNames = state.seatMembers?.let { seated -> seated.map { memberDisplayName(it, seated, action.names) } } ?: state.seatNames,
    )

    is GameAction.SeatNamesSet -> state.copy(seatMembers = action.members, seatNames = action.names)

    is GameAction.HandDealt -> state.copy(
        // the first deal moves us from the lobby into the game
        phase = if (state.phase == GamePhase.LOBBY) GamePhase.BIDDING else state.phase,
        hand = state.hand + action.cards,
    )

    is GameAction.CardPlayed -> state.copy(
        hand = state.hand.filter { it.id != action.card.id },
        playedCards = state.playedCards + PlayedCardModel(action.card, action.playerIndex),
    )

    is GameAction.ActivePlayerChanged -> state.copy(activePlayer = action.playerIndex)

    is GameAction.TrickScored -> state.copy(
        score = state.score + action.scoreDelta,
        tricks = state.tricks + action.tricksDelta,
    )

    is GameAction.BidPlaced -> state.copy(
        currentBid = when (val bid = action.bid) {
            BidValue.Pass -> state.currentBid
            is BidValue.Amount -> bid.value
        },
        bidsPlaced = state.bidsPlaced + 1,
        highBidder = if (action.bid is BidValue.Amount) action.playerIndex else state.highBidder,
    )

    is GameAction.BidWon -> state.copy(
        bidWinner = action.playerIndex,
        finalBid = action.bid,
        phase = GamePhase.CHOOSING_TRUMP,
    )

    is GameAction.TrumpSet -> state.copy(
        trumpSuit = action.suit ?: state.trumpSuit,
        trumpExposed = action.exposed || state.trumpExposed,
        phase = if (state.phase == GamePhase.CHOOSING_TRUMP) GamePhase.PLAYING else state.phase,
    )

    is GameAction.TrumpRevealed -> state.copy(
        trumpSuit = action.suit,
        trumpExposed = true,
        phase = if (state.phase == GamePhase.CHOOSING_TRUMP) GamePhase.PLAYING else state.phase,
    )

    is GameAction.RequestReceived -> state.copy(pendingRequest = action.request)

    GameAction.RequestCleared -> state.copy(pendingRequest = null)

    GameAction.TrickCleared -> state.copy(playedCards = emptyList())

    is GameAction.TrickEnded -> {
        val ours = action.winner == 0 || action.winner == 2
        val theirs = !ours && action.winner != null
        state.copy(
            // only the completed trick leaves the table — a card already led to
            // the next trick (possible at bot speed) must survive
            playedCards = state.playedCards.drop(4),
            score = if (ours) state.score + action.points else state.score,
            tricks = if (ours) state.tricks + 1 else state.tricks,
            theirScore = if (theirs) state.theirScore + action.points else state.theirScore,
            theirTricks = if (theirs) state.theirTricks + 1 else state.theirTricks,
        )
    }

    is GameAction.HandFinished -> state.copy(
        phase = GamePhase.HAND_FINISHED,
        points = action.points,
        score = action.points[0] + action.points[2],
        theirScore = action.points[1] + action.points[3],
        activePlayer = null,
        pendingRequest = null,
    )

    is GameAction.HandResult -> {
        // exactly one team's score moves per hand; a zero swing is a restored
        // snapshot re-announcing a hand already counted
        val swing = action.us - state.matchUs - (action.them - state.matchThem)
        state.copy(
            matchUs = action.us,
            matchThem = action.them,
            matchTarget = action.target,
            handsWon = action.handsWon,
            handResults = if (swing == 0) state.handResults else state.handResults + swing,
        )
    }

    // everything a single hand owns goes back to its initial value;
    // the room, the seats, and the match score live on
    GameAction.HandReset -> state.copy(
        phase = GamePhase.BIDDING,
        hand = emptyList(),
        playedCards = emptyList(),
        activePlayer = null,
        score = 0,
        tricks = 0,
        theirScore = 0,
        theirTricks = 0,
        currentBid = 16,
        bidsPlaced = 0,
        highBidder = null,
        bidWinner = null,
        finalBid = null,
        trumpSuit = null,
        trumpExposed = false,
        pendingRequest = null,
        points = null,
        handNumber = state.handNumber + 1,
    )

    is GameAction.MatchOver -> state.copy(
        phase = GamePhase.FINISHED,
        matchWinner = action.winner,
        handsWon = action.handsWon,
        matchUs = action.us,
        matchThem = action.them,
        activePlayer = null,
        pendingRequest = null,
    )

    is GameAction.SnapshotRestored -> action.model
}

// Mirrors the play rules in game.rkt — used only as a UX guard; the server
// remains the authority. Follow suit if you can; trumping never excuses
// breaking suit. After calling for the exposure you must trump if able.
fun isLegalPlay(model: GameModel, card: CardModel): Boolean {
    val request = model.pendingRequest as? PendingRequest.Play ?: return false
    if (
        request.mustTrump &&
        request.trumpSuit != null &&
        model.hand.any { it.suit == request.trumpSuit }
    ) {
        return card.suit == request.trumpSuit
    }
    if (request.firstSuit == null) return true
    if (card.suit == request.firstSuit) return true
    return model.hand.none { it.suit == request.firstSuit }
}

private val BOT_MEMBER = Regex("bot-[0-9]+")

fun isBotMember(member: String): Boolean = BOT_MEMBER.matches(member)

// Host duties mid-match (the between-hands deal button) belong to the
// original host — the last member in seat order — while their seat is
// still human; a botted host seat passes the duty to the first human.
// Mirrors the server's acting-host.
fun actingHostEmail(members: List<String>): String? {
    fun isHuman(member: String) = !isBotMember(member)
    val last = members.lastOrNull()
    if (last != null && isHuman(last)) return last
    return members.firstOrNull { isHuman(it) }
}

// Expose-trump is offered when we cannot follow suit and trump is still hidden.
fun canExposeTrump(model: GameModel): Boolean {
    val request = model.pendingRequest as? PendingRequest.Play ?: return false
    if (model.trumpExposed || request.trumpSuit != null) return false
    if (request.firstSuit == null) return false
    return model.hand.none { it.suit == request.firstSuit }
}

private fun suitLabel(suit: Suit): String = when (suit) {
    Suit.SPADES -> "♠ Spades"
    Suit.HEARTS -> "♥ Hearts"
    Suit.DIAMONDS -> "♦ Diamonds"
    Suit.CLUBS -> "♣ Clubs"
}

// Brief one-line explanation when a player taps an unplayable card.
fun unplayableReason(model: GameModel): String? {
    if (model.phase != GamePhase.PLAYING) return null
    val request = model.pendingRequest as? PendingRequest.Play ?: return "Wait for your turn"
    if (
        request.mustTrump &&
        request.trumpSuit != null &&
        model.hand.any { it.suit == request.trumpSuit }
    ) {
        return "Must play ${suitLabel(request.trumpSuit)} trump"
    }
    if (
        request.firstSuit != null &&
        model.hand.any { it.suit == request.firstSuit }
    ) {
        return "Must follow ${suitLabel(request.firstSuit)}"
    }
    return "Can't play this card"
}

/** What the player whose turn it is does, in a word. The web's turnWord says the same. */
fun turnWord(model: GameModel): String = when {
    model.phase == GamePhase.BIDDING -> "bidding"
    choosingTrump(model) -> "choosing trump"
    else -> "playing"
}

/**
 * Whether trump is still being chosen. Only the chooser hears that it's set: to everyone else the phase lingers until
 * their own first play, while the others already play. The last four cards come once trump is set.
 */
fun choosingTrump(model: GameModel): Boolean =
    model.phase == GamePhase.CHOOSING_TRUMP && model.hand.size < FULL_HAND &&
        (model.activePlayer == null || model.activePlayer == model.bidWinner)

// Mirrors game.rkt match-winner: +target wins, or -target busts when target > 0.
fun isMatchDecided(us: Int, them: Int, target: Int): Boolean {
    if (us >= target || them >= target) return true
    return target > 0 && (us <= -target || them <= -target)
}

fun countHumanMembers(members: List<String>): Int = members.count { !isBotMember(it) }

// Mirrors storage.rkt standings bonus constants (Quick +10, Classic +15, 2+ humans +5).
fun matchWinBonus(target: Int, humans: Int): Int =
    (if (target >= 6) 15 else 10) + (if (humans >= 2) 5 else 0)

fun matchPointsEarned(weWon: Boolean, handsWon: Int, target: Int, humans: Int): Int =
    handsWon * 2 + if (weWon) matchWinBonus(target, humans) else 0

fun bustReasonNote(us: Int, them: Int, target: Int): String {
    if (target <= 0) return ""
    if (them <= -target) return "They busted at −${-them} — you win!"
    if (us <= -target) return "Busted at −${-us}"
    return ""
}

data class MatchStandingsCardData(
    val rank: Int, // 0 when unnamed/unranked
    val named: Boolean,
    val weeklyPoints: Int,
    val earnedPts: Int,
    val progress: Float, // 0..1 toward the player directly above, or 1 when #1
    val goalLabel: String,
    val neighbors: List<StandingsRow>,
)

fun matchStandingsCard(data: StandingsData, earnedPts: Int): MatchStandingsCardData {
    val you = data.you
    val rows = data.rows
    val named = you.named
    val rank = if (named) you.rank else 0
    val progress: Float
    val goalLabel: String
    val neighbors: List<StandingsRow>

    if (named && rank > 0) {
        val idx = rows.indexOfFirst { it.isYou || it.rank == rank }
        if (rank == 1) {
            progress = 1f
            goalLabel = "Leading this week ✦"
        } else {
            val above = if (idx > 0) rows[idx - 1] else rows.firstOrNull { it.rank == rank - 1 }
            if (above != null) {
                val gap = maxOf(1, above.points - you.points)
                progress = (you.points.toFloat() / maxOf(1, above.points).toFloat()).coerceIn(0.1f, 1f)
                goalLabel = "$gap pts to #${above.rank} ${above.name}"
            } else {
                progress = 0.5f
                goalLabel = "Rank #$rank this week"
            }
        }
        neighbors = if (idx >= 0) {
            val start = (idx - 1).coerceAtMost((rows.size - 3).coerceAtLeast(0)).coerceAtLeast(0)
            rows.subList(start, minOf(rows.size, start + 3))
        } else {
            rows.take(3)
        }
    } else {
        val potentialRank = rows.count { it.points > you.points } + 1
        val above = if (potentialRank > 1) rows.getOrNull(potentialRank - 2) else null
        progress = when {
            above != null -> (you.points.toFloat() / maxOf(1, above.points).toFloat()).coerceIn(0.1f, 1f)
            you.points > 0 -> 1f
            else -> 0.15f
        }
        goalLabel = "Save a name to claim #$potentialRank"
        neighbors = rows.take(2)
    }

    return MatchStandingsCardData(
        rank = rank,
        named = named,
        weeklyPoints = you.points,
        earnedPts = earnedPts,
        progress = progress,
        goalLabel = goalLabel,
        neighbors = neighbors,
    )
}
