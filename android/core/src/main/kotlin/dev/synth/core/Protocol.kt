// Port of app/src/net/protocol.ts. Keep the two in step.
//
// Typed encode/decode for the Racket server's s-expression protocol.
// Player indices in ServerEvents are *server* seat indices (positions in the
// server's players list); GameSession translates them to view indices.
package dev.synth.core

import kotlin.math.floor

// What this client speaks; announced by client-hello. The web client sends one
// too, with a version of its own.
const val PROTOCOL_VERSION = 3
const val CLIENT_PLATFORM = "android"

// --- card mapping (mirrors deck generation in game.rkt) ---

private val RANK_TO_NAME = mapOf(
    Rank.J to "jack", Rank.Q to "queen", Rank.K to "king", Rank.A to "ace",
    Rank.TEN to "ten", Rank.NINE to "nine", Rank.EIGHT to "eight", Rank.SEVEN to "seven",
)

private val NAME_TO_RANK = RANK_TO_NAME.entries.associate { (rank, name) -> name to rank }

// game.rkt's numeric rank doubles as trick strength: J > 9 > A > 10 > K > Q > 8 > 7
private val RANK_TO_NUM = mapOf(
    Rank.J to 7, Rank.NINE to 6, Rank.A to 5, Rank.TEN to 4,
    Rank.K to 3, Rank.Q to 2, Rank.EIGHT to 1, Rank.SEVEN to 0,
)

private val RANK_TO_POINTS = mapOf(
    Rank.J to 3, Rank.NINE to 2, Rank.A to 1, Rank.TEN to 1,
    Rank.K to 0, Rank.Q to 0, Rank.EIGHT to 0, Rank.SEVEN to 0,
)

private val SERVER_TO_SUIT = mapOf(
    "heart" to Suit.HEARTS, "diamond" to Suit.DIAMONDS, "club" to Suit.CLUBS, "spade" to Suit.SPADES,
)

private val SUIT_TO_SERVER = SERVER_TO_SUIT.entries.associate { (name, suit) -> suit to name }

fun cardId(suit: Suit, rank: Rank): String = "${suit.id}-${rank.id}"

fun cardPoints(card: CardModel): Int = RANK_TO_POINTS.getValue(card.rank)

fun decodeCard(expr: SExpr): CardModel {
    if (expr !is Prefab || expr.name != "card") {
        throw IllegalArgumentException("protocol: not a card: ${writeSExpr(expr)}")
    }
    val name = expr.fields.getOrNull(0) as? Sym
    val suit = expr.fields.getOrNull(2) as? Sym
    if (name == null || suit == null) {
        throw IllegalArgumentException("protocol: malformed card: ${writeSExpr(expr)}")
    }
    val rank = NAME_TO_RANK[name.name]
    val suitName = SERVER_TO_SUIT[suit.name]
    if (rank == null || suitName == null) {
        throw IllegalArgumentException("protocol: unknown card ${name.name}/${suit.name}")
    }
    return CardModel(cardId(suitName, rank), suitName, rank)
}

fun encodeCard(card: CardModel): Prefab = Prefab(
    "card",
    listOf(
        sym(RANK_TO_NAME.getValue(card.rank)),
        SNum(RANK_TO_NUM.getValue(card.rank)),
        sym(SUIT_TO_SERVER.getValue(card.suit)),
        SNum(RANK_TO_POINTS.getValue(card.rank)),
    ),
)

fun decodeSuit(expr: SExpr?): Suit? = (expr as? Sym)?.let { SERVER_TO_SUIT[it.name] }

// --- server events ---

sealed interface BidValue {
    data object Pass : BidValue
    data class Amount(val value: Int) : BidValue
}

data class RoomInfo(
    val host: String,
    val name: String,
    val members: List<String>,
    val target: Int, // game points this table plays to
)

data class BidPair(val value: Int, val seat: Int)

data class TrickPlay(val seat: Int, val card: CardModel)

data class LeaderboardRow(val name: String, val played: Int, val won: Int)

enum class StandingsWindow(val wire: String) {
    WEEK("week"),
    ALL("all"),
}

data class StandingsYou(
    val rank: Int, // 0 when unranked
    val name: String,
    val named: Boolean,
    val points: Int,
    val played: Int,
    val won: Int,
    val handsPlayed: Int,
    val handsWon: Int,
)

data class StandingsRow(
    val rank: Int,
    val name: String,
    val points: Int,
    val played: Int,
    val won: Int,
    val handsWon: Int,
    val isYou: Boolean,
)

data class StandingsData(
    val window: StandingsWindow,
    val you: StandingsYou,
    val rows: List<StandingsRow>,
)

enum class SnapshotStage(val id: String) {
    BIDDING("bidding"),
    CHOOSING_TRUMP("choosing-trump"),
    PLAYING("playing"),
    BETWEEN_HANDS("between-hands"),
}

enum class Team(val id: String) { EVENS("evens"), ODDS("odds") }

// Hands each team has won in this match, by server seat. Absent when a match saved by an older server doesn't say.
data class HandsWon(val evens: Int, val odds: Int)

// The lost seat the table is voting on.
data class LostSeat(val seat: Int, val email: String)

// Mid-match view for a reconnecting client, straight from the server's
// shadow of the running game. Seats are *server* indices throughout.
data class MatchSnapshot(
    val room: String,
    val members: List<String>,
    val yourSeat: Int,
    val handNumber: Int,
    val evens: Int,
    val odds: Int,
    val target: Int,
    val stage: SnapshotStage,
    val highBid: BidPair?,
    val bidResult: BidPair?,
    val trumpSuit: Suit?, // only revealed to the bidder pre-exposure
    val trumpExposed: Boolean,
    val yourHand: List<CardModel>,
    val trickLeader: Int,
    val trick: List<TrickPlay>,
    val points: Map<Int, Int>, // seat → card points taken
    val tricks: Map<Int, Int>, // seat → tricks taken
    val lastResult: ServerEvent?, // hand-result, between hands
    val awaiting: Int?, // whose answer the server wants
    val turnEndsIn: Int?, // seconds left on the awaited bid, trump or card, when one is due
    val request: ServerEvent?, // the pending request, when it is ours
    val nextHandIn: Int? = null, // between hands: seconds until the next one deals itself
    val handsWon: HandsWon? = null,
    val vote: LostSeat? = null,
)

/** What an invite link's table is up to, from (room-status …): open with seats left, full, its match under way or
 * over, closed by its host, or unknown to the server. */
enum class TableState(val wire: String) {
    OPEN("open"), FULL("full"), PLAYING("playing"), FINISHED("finished"), CLOSED("closed"), GONE("gone"),
}

/** What a player shown to others is doing, as far as an invite goes. */
enum class PlayerStatus(val wire: String) {
    AVAILABLE("available"), AT_TABLE("at-table"), SEARCHING("searching"), IN_MATCH("in-match"), AWAY("away"),
}

/** [ago]: seconds since they were last here. [invited]: an invite of ours is waiting for them. */
data class PlayerEntry(
    val id: String,
    val name: String,
    val status: PlayerStatus,
    val ago: Int,
    val together: Boolean,
    val invited: Boolean,
)

/** Ourselves, as the others see us: [name] is null when there is none to show. */
data class PlayerSelf(val id: String, val name: String?, val listed: Boolean)

/** An invite left for us while we were away. */
data class WaitingInvite(val id: String, val name: String, val status: PlayerStatus, val ago: Int)

/** Who is here, and invites. They never wait for the table's pacing. */
sealed interface PlayerEvent : ServerEvent {
    data class PlayersOnline(val count: Int) : PlayerEvent
    data class Players(val you: PlayerSelf?, val players: List<PlayerEntry>) : PlayerEvent
    data class Listed(val listed: Boolean) : PlayerEvent
    data class InviteResult(val to: String, val result: String) : PlayerEvent
    data class InviteAnswer(val id: String, val answer: String) : PlayerEvent
    data class Invited(
        val invite: Int,
        val id: String,
        val name: String,
        val table: String,
        val seated: Int,
        val target: Int,
        val seconds: Int,
    ) : PlayerEvent
    data class InviteOver(val invite: Int) : PlayerEvent
    data class LeftInvites(val invites: List<WaitingInvite>) : PlayerEvent
    data class PlayerBlocked(val id: String) : PlayerEvent
}

sealed interface ServerEvent {
    /** A newer connection of ours, on another device, has taken over, and this one may no longer play. */
    data object SessionReplaced : ServerEvent
    /** Comes before RoomCreated when the name we asked for was taken: the table's name, for its invite link too. */
    data class TableName(val name: String) : ServerEvent
    data object RoomCreated : ServerEvent
    data object RoomJoined : ServerEvent
    data object RoomLeft : ServerEvent
    data object RoomClosed : ServerEvent
    data class RoomStatus(val roomName: String, val state: TableState, val seated: Int, val target: Int) : ServerEvent
    data object RemovedFromRoom : ServerEvent
    data class ActiveRooms(val rooms: List<RoomInfo>) : ServerEvent
    data class StartGameFailed(
        val reason: String,
        val away: List<String>? = null, // whose connection has dropped, when that is why
    ) : ServerEvent
    data class RoomMembers(
        val members: List<String>,
        val target: Int? = null, // what the table plays to, when broadcast
        // who sits where, in the seat order the match will use: null is an empty seat
        val seats: List<String?>? = null,
        val away: List<String>? = null, // members whose connection dropped, their seats kept for a while
    ) : ServerEvent
    data object GameStarted : ServerEvent
    data object GameAborted : ServerEvent
    data class HandDealt(val cards: List<CardModel>) : ServerEvent
    data class Turn(val playerIndex: Int) : ServerEvent
    data class BidRequested(val minBid: Int) : ServerEvent
    data class BidPlaced(val playerIndex: Int, val bid: BidValue) : ServerEvent
    data class BidResult(val bid: Int, val playerIndex: Int) : ServerEvent
    data object ChooseTrumpRequested : ServerEvent
    data class TrumpSelected(val suit: Suit? = null) : ServerEvent // the suit reaches only the bidder
    data class CardPlayed(val playerIndex: Int, val card: CardModel) : ServerEvent
    data class TrumpExposed(val playerIndex: Int, val suit: Suit) : ServerEvent
    data class PlayRequested(
        val cardsPlayed: List<CardModel>,
        val trumpSuit: Suit?,
        val firstSuit: Suit?,
    ) : ServerEvent
    data class PointsWon(val points: Map<Int, Int>) : ServerEvent

    // game points after a hand; bidder is a *server* seat index and
    // evens/odds are the server-side teams (seat parity)
    data class HandResult(
        val hand: Int,
        val bidder: Int,
        val bid: Int,
        val made: Boolean,
        val delta: Int,
        val evens: Int,
        val odds: Int,
        val target: Int,
        val handsWon: HandsWon? = null,
    ) : ServerEvent
    data class MatchOver(
        val winner: Team,
        val evens: Int,
        val odds: Int,
        val hands: Int,
        val handsWon: HandsWon? = null,
    ) : ServerEvent
    data class PlayerDisconnected(val email: String, val graceSeconds: Int) : ServerEvent
    data class PlayerReconnected(val email: String) : ServerEvent
    data class EmotePlayed(val seat: Int, val emote: String) : ServerEvent
    /** A bid, trump, card or (after a hand-result) the next deal is due from this seat within this many seconds, or
     * the server does it for them. */
    data class TurnTimer(val seat: Int, val seconds: Int) : ServerEvent
    /** The seat's time ran out: the bid, trump or card the server picks for them follows. */
    data class TimedOut(val seat: Int) : ServerEvent
    data class SeatAbandoned(val seat: Int, val email: String) : ServerEvent
    data class SeatReplaced(
        val seat: Int,
        val email: String, // the bot now in the seat, or its own player, back before the vote was decided
        val members: List<String>, // full seat list, post-replacement
    ) : ServerEvent
    data class GameSnapshot(val snapshot: MatchSnapshot) : ServerEvent
    data class NoRunningGame(val replaced: Boolean = false) : ServerEvent // replaced: a bot took our seat
    /** Our own name as others see it, or "" when there is none to show. */
    data class NameSet(val name: String) : ServerEvent
    /** The names behind the emails in what follows, ours included. */
    data class PlayerNames(val names: Map<String, String>) : ServerEvent
    data class Leaderboard(val rows: List<LeaderboardRow>) : ServerEvent
    data class Standings(val standings: StandingsData) : ServerEvent

    // Play online: the forming group, pushed whenever it changes
    data class SearchStatus(
        val found: Int, // humans in the group, including us
        val names: List<String>, // their display names
        val secondsLeft: Int, // until bots fill the empty seats
        val members: List<String> = emptyList(), // their member ids, same order (older servers: none)
    ) : ServerEvent
    data object SearchCancelled : ServerEvent
    data class ServerError(val message: String) : ServerEvent

    data object UserConnected : ServerEvent // the answer to connect-user
    data object LeaveAnswered : ServerEvent // to leave-game: we're out, or there was no match to leave

    // Answers to client-hello.
    data class ProtocolOk(val version: Int) : ServerEvent
    data class UpdateRequired(val minVersion: Int) : ServerEvent

    data object Disconnected : ServerEvent
    data class Ignored(val raw: String) : ServerEvent
}

private fun memberName(expr: SExpr?): String = when (expr) {
    is SStr -> expr.value
    is Sym -> expr.name
    else -> throw IllegalArgumentException(
        "protocol: unexpected room member ${expr?.let { writeSExpr(it) }}"
    )
}

private fun memberNames(expr: SExpr?): List<String>? = (expr as? SList)?.items?.map(::memberName)

private fun isName(expr: SExpr?): Boolean = expr is SStr || expr is Sym

// `typeof x === "number"` for the integers this protocol carries.
private fun asInt(expr: SExpr?): Int? {
    val value = (expr as? SNum)?.value ?: return null
    return if (value == floor(value) && value >= Int.MIN_VALUE && value <= Int.MAX_VALUE) value.toInt() else null
}

fun decodeServerEvent(frame: String): ServerEvent? {
    val trimmed = frame.trim { isJsSpace(it) }
    if (trimmed == "" || trimmed == "#<void>") return null

    val expr = try {
        parseSExpr(trimmed)
    } catch (_: Exception) {
        return ServerEvent.Ignored(trimmed)
    }
    // Malformed cards and members throw. On the web that throw escapes the
    // socket's message handler and just loses the frame; here it must not
    // kill the event loop, so the frame is Ignored, with the same effect.
    return try {
        decodeServerExpr(expr, trimmed)
    } catch (_: IllegalArgumentException) {
        ServerEvent.Ignored(trimmed)
    }
}

// Also used to decode messages embedded inside a game-snapshot (the pending
// request, the between-hands result).
fun decodeServerExpr(expr: SExpr, trimmed: String = writeSExpr(expr)): ServerEvent? {
    if (isSym(expr, "room-created")) return ServerEvent.RoomCreated
    if (isSym(expr, "room-joined")) return ServerEvent.RoomJoined
    if (isSym(expr, "room-left")) return ServerEvent.RoomLeft
    if (isSym(expr, "search-cancelled")) return ServerEvent.SearchCancelled
    if (isSym(expr, "user-connected") || isSym(expr, "user-reconnected")) return ServerEvent.UserConnected
    if (isSym(expr, "not-in-a-game")) return ServerEvent.LeaveAnswered
    val ignored = ServerEvent.Ignored(trimmed)
    if (expr !is SList || expr.items.isEmpty()) return ignored
    val head = expr.items[0] as? Sym ?: return ignored
    val rest = expr.items.drop(1)

    when (head.name) {
        "session-replaced" -> return ServerEvent.SessionReplaced

        "leaving" -> return ServerEvent.LeaveAnswered

        "table-name" -> {
            val name = rest.getOrNull(0) as? SStr ?: return ignored
            return ServerEvent.TableName(name.value)
        }

        "name-set" -> {
            val name = rest.getOrNull(0) as? SStr ?: return ignored
            return ServerEvent.NameSet(name.value)
        }

        "player-names" -> {
            val pairs = rest.getOrNull(0) as? SList ?: return ignored
            return ServerEvent.PlayerNames(
                pairs.items.mapNotNull { pair ->
                    val (email, name) = (pair as? SList)?.items?.takeIf { it.size == 2 } ?: return@mapNotNull null
                    if (email is SStr && name is SStr) email.value to name.value else null
                }.toMap(),
            )
        }

        "room-members" -> {
            val members = rest.getOrNull(1) as? SList ?: return ignored
            val seats = (rest.getOrNull(3) as? SList)?.items?.map { seat -> if ((seat as? SStr)?.value == "") null else memberName(seat) }
            return ServerEvent.RoomMembers(members.items.map(::memberName), asInt(rest.getOrNull(2)), seats, memberNames(rest.getOrNull(4)))
        }

        "game-started" -> return ServerEvent.GameStarted

        "game-aborted" -> return ServerEvent.GameAborted

        "room-closed" -> return ServerEvent.RoomClosed

        "room-status" -> {
            val name = rest.getOrNull(0)
            val state = TableState.entries.firstOrNull { it.wire == (rest.getOrNull(1) as? Sym)?.name }
            if (!isName(name) || state == null) return ignored
            return ServerEvent.RoomStatus(memberName(name), state, asInt(rest.getOrNull(2)) ?: 0, asInt(rest.getOrNull(3)) ?: 0)
        }

        "removed-from-room" -> return ServerEvent.RemovedFromRoom

        "start-game-failed" ->
            return ServerEvent.StartGameFailed(
                (rest.getOrNull(0) as? Sym)?.name ?: "unknown",
                memberNames(rest.getOrNull(1)),
            )

        "active-rooms" -> {
            val roomList = rest.getOrNull(0) as? SList ?: return ignored
            val rooms = roomList.items.mapNotNull { entry ->
                val host = assocValue(entry, "host")
                val name = assocValue(entry, "name")
                val members = assocValue(entry, "members")
                if (!isName(name)) return@mapNotNull null
                RoomInfo(
                    host = if (isName(host)) memberName(host) else "",
                    name = memberName(name),
                    members = (members as? SList)?.items?.map(::memberName) ?: emptyList(),
                    target = asInt(assocValue(entry, "target")) ?: 6,
                )
            }
            return ServerEvent.ActiveRooms(rooms)
        }

        "hand" -> {
            val cards = rest.getOrNull(1) as? SList ?: return ignored
            return ServerEvent.HandDealt(cards.items.map(::decodeCard))
        }

        "turn" -> return ServerEvent.Turn(asInt(rest.getOrNull(0)) ?: return ignored)
        "turn-timer" -> return ServerEvent.TurnTimer(
            asInt(rest.getOrNull(0)) ?: return ignored,
            asInt(rest.getOrNull(1)) ?: return ignored,
        )
        "timed-out" -> return ServerEvent.TimedOut(asInt(rest.getOrNull(0)) ?: return ignored)

        // the server sends the minimum acceptable bid (16 to open, else high+1)
        "request-bid" -> return ServerEvent.BidRequested(asInt(rest.getOrNull(0)) ?: return ignored)

        "bid-placed" -> {
            val playerIndex = asInt(rest.getOrNull(0)) ?: return ignored
            val bid = rest.getOrNull(1)
            return ServerEvent.BidPlaced(
                playerIndex,
                if (isSym(bid, "pass")) BidValue.Pass else BidValue.Amount(asInt(bid) ?: return ignored),
            )
        }

        "bid-result" -> {
            val result = rest.getOrNull(0) as? SPair ?: return ignored
            return ServerEvent.BidResult(
                bid = asInt(result.car) ?: return ignored,
                playerIndex = asInt(result.cdr) ?: return ignored,
            )
        }

        "choose-trump" -> return ServerEvent.ChooseTrumpRequested

        "trump-selected" -> return ServerEvent.TrumpSelected(decodeSuit(rest.getOrNull(0)))

        "played" -> {
            val playerIndex = asInt(rest.getOrNull(0)) ?: return ignored
            val card = rest.getOrNull(1)
            if (isSym(card, "expose-trump")) {
                val suit = decodeSuit(rest.getOrNull(2)) ?: return ignored
                return ServerEvent.TrumpExposed(playerIndex, suit)
            }
            return ServerEvent.CardPlayed(playerIndex, decodeCard(card ?: return ignored))
        }

        "play-card" -> {
            val cardsPlayed = assocValue(expr, "cards-played")
            val gameState = assocValue(expr, "game-state")
            return ServerEvent.PlayRequested(
                cardsPlayed = (cardsPlayed as? SList)?.items?.map(::decodeCard) ?: emptyList(),
                trumpSuit = decodeSuit(assocValue(gameState, "trump-suit")),
                firstSuit = decodeSuit(assocValue(gameState, "first-suit")),
            )
        }

        "points-won" -> {
            val hash = rest.getOrNull(0) as? SHash ?: return ignored
            val points = LinkedHashMap<Int, Int>()
            for ((k, v) in hash.entries) {
                points[asInt(k) ?: return ignored] = asInt(v) ?: return ignored
            }
            return ServerEvent.PointsWon(points)
        }

        "hand-result" -> {
            val body = rest.getOrNull(0)
            fun num(key: String) = asInt(assocValue(body, key))
            return ServerEvent.HandResult(
                hand = num("hand") ?: return ignored,
                bidder = num("bidder") ?: return ignored,
                bid = num("bid") ?: return ignored,
                made = assocValue(body, "made") == SBool(true),
                delta = num("delta") ?: return ignored,
                evens = num("evens") ?: return ignored,
                odds = num("odds") ?: return ignored,
                target = num("target") ?: return ignored,
                handsWon = decodeHandsWon(body),
            )
        }

        "player-disconnected" -> {
            val email = rest.getOrNull(0)
            if (!isName(email)) return ignored
            return ServerEvent.PlayerDisconnected(memberName(email), asInt(rest.getOrNull(1)) ?: 0)
        }

        "player-reconnected" -> {
            val email = rest.getOrNull(0)
            if (!isName(email)) return ignored
            return ServerEvent.PlayerReconnected(memberName(email))
        }

        "no-running-game" -> return ServerEvent.NoRunningGame(replaced = isSym(rest.getOrNull(0), "replaced"))

        "leaderboard" -> {
            val body = rest.getOrNull(0) as? SList ?: return ignored
            val rows = body.items.mapNotNull { entry ->
                if (entry !is SList || entry.items.size < 3) return@mapNotNull null
                val name = entry.items[0]
                val played = asInt(entry.items[1])
                val won = asInt(entry.items[2])
                if (!isName(name) || played == null || won == null) return@mapNotNull null
                LeaderboardRow(memberName(name), played, won)
            }
            return ServerEvent.Leaderboard(rows)
        }

        "standings" -> {
            val standings = decodeStandings(rest.getOrNull(0)) ?: return ignored
            return ServerEvent.Standings(standings)
        }

        "emote-played" -> {
            val seat = asInt(rest.getOrNull(0)) ?: return ignored
            val emote = rest.getOrNull(1) as? Sym ?: return ignored
            return ServerEvent.EmotePlayed(seat, emote.name)
        }

        "seat-abandoned" -> {
            val seat = asInt(rest.getOrNull(0)) ?: return ignored
            val email = rest.getOrNull(1)
            if (!isName(email)) return ignored
            return ServerEvent.SeatAbandoned(seat, memberName(email))
        }

        "seat-replaced" -> {
            val seat = asInt(rest.getOrNull(0)) ?: return ignored
            val email = rest.getOrNull(1)
            val members = rest.getOrNull(2) as? SList ?: return ignored
            if (!isName(email)) return ignored
            return ServerEvent.SeatReplaced(seat, memberName(email), members.items.map(::memberName))
        }

        "game-snapshot" -> {
            val snapshot = decodeSnapshot(rest.getOrNull(0)) ?: return ignored
            return ServerEvent.GameSnapshot(snapshot)
        }

        "match-over" -> {
            val body = rest.getOrNull(0)
            val winner = (assocValue(body, "winner") as? Sym)?.name
            return ServerEvent.MatchOver(
                winner = Team.entries.firstOrNull { it.id == winner } ?: return ignored,
                evens = asInt(assocValue(body, "evens")) ?: return ignored,
                odds = asInt(assocValue(body, "odds")) ?: return ignored,
                hands = asInt(assocValue(body, "hands")) ?: return ignored,
                handsWon = decodeHandsWon(body),
            )
        }

        "search-status" -> {
            val body = rest.getOrNull(0)
            val found = asInt(assocValue(body, "found")) ?: return ignored
            val secondsLeft = asInt(assocValue(body, "seconds-left")) ?: return ignored
            val names = (assocValue(body, "names") as? SList)?.items?.filter(::isName)?.map(::memberName)
            val members = (assocValue(body, "members") as? SList)?.items?.filter(::isName)?.map(::memberName)
            return ServerEvent.SearchStatus(found, names ?: emptyList(), maxOf(0, secondsLeft), members ?: emptyList())
        }

        "search-cancelled" -> return ServerEvent.SearchCancelled

        "players-online", "players", "listed", "invite-result", "invite-answer", "invited", "invite-over",
        "left-invites", "player-blocked" -> return decodePlayerEvent(head.name, rest) ?: ignored

        "error" -> return ServerEvent.ServerError(writeSExpr(rest.getOrNull(0) ?: sym("unknown")))

        "protocol-ok" -> return ServerEvent.ProtocolOk(asInt(rest.getOrNull(0)) ?: return ignored)

        "update-required" -> return ServerEvent.UpdateRequired(asInt(rest.getOrNull(0)) ?: return ignored)

        else -> return ignored
    }
}

private fun isTrue(expr: SExpr?): Boolean = (expr as? SBool)?.value == true

private fun decodeStatus(expr: SExpr?): PlayerStatus =
    PlayerStatus.entries.firstOrNull { it.wire == (expr as? Sym)?.name } ?: PlayerStatus.AWAY

private fun decodePlayerEvent(head: String, rest: List<SExpr>): PlayerEvent? {
    val first = rest.getOrNull(0)
    val text = (first as? SStr)?.value
    fun word() = (rest.getOrNull(1) as? Sym)?.name
    fun string(body: SExpr?, key: String) = (assocValue(body, key) as? SStr)?.value
    return when (head) {
        "players-online" -> asInt(first)?.let(PlayerEvent::PlayersOnline)
        "players" -> {
            val players = assocValue(first, "players") as? SList ?: return null
            val you = assocValue(first, "you")
            PlayerEvent.Players(
                string(you, "id")?.let { PlayerSelf(it, string(you, "name"), isTrue(assocValue(you, "listed"))) },
                players.items.mapNotNull { entry ->
                    PlayerEntry(
                        id = string(entry, "id") ?: return@mapNotNull null,
                        name = string(entry, "name") ?: return@mapNotNull null,
                        status = decodeStatus(assocValue(entry, "status")),
                        ago = asInt(assocValue(entry, "ago")) ?: 0,
                        together = isTrue(assocValue(entry, "together")),
                        invited = isTrue(assocValue(entry, "invited")),
                    )
                },
            )
        }
        "listed" -> PlayerEvent.Listed(isTrue(first))
        "invite-result" -> PlayerEvent.InviteResult(text ?: return null, word() ?: return null)
        "invite-answer" -> PlayerEvent.InviteAnswer(text ?: return null, word() ?: return null)
        "invited" -> PlayerEvent.Invited(
            invite = asInt(assocValue(first, "invite")) ?: return null,
            id = string(first, "id") ?: return null,
            name = string(first, "name") ?: return null,
            table = string(first, "table") ?: return null,
            seated = asInt(assocValue(first, "seated")) ?: 1,
            target = asInt(assocValue(first, "target")) ?: 6,
            seconds = asInt(assocValue(first, "seconds")) ?: return null,
        )
        "invite-over" -> asInt(first)?.let(PlayerEvent::InviteOver)
        "left-invites" -> PlayerEvent.LeftInvites((first as? SList ?: return null).items.mapNotNull { entry ->
            WaitingInvite(
                id = string(entry, "id") ?: return@mapNotNull null,
                name = string(entry, "name") ?: return@mapNotNull null,
                status = decodeStatus(assocValue(entry, "status")),
                ago = asInt(assocValue(entry, "ago")) ?: 0,
            )
        })
        "player-blocked" -> text?.let(PlayerEvent::PlayerBlocked)
        else -> null
    }
}

// (17 . 1) → BidPair; anything else → null
private fun decodeBidPair(value: SExpr?): BidPair? {
    if (value !is SPair) return null
    return BidPair(asInt(value.car) ?: return null, asInt(value.cdr) ?: return null)
}

// The body's hands-won field; null when it is #f or absent.
private fun decodeHandsWon(body: SExpr?): HandsWon? {
    val handsWon = assocValue(body, "hands-won")
    return HandsWon(
        evens = asInt(assocValue(handsWon, "evens")) ?: return null,
        odds = asInt(assocValue(handsWon, "odds")) ?: return null,
    )
}

// ((0 . 5) (1 . 0) …) → Map seat → number
private fun decodeSeatMap(value: SExpr?): Map<Int, Int> {
    val map = LinkedHashMap<Int, Int>()
    if (value is SList) {
        for (entry in value.items) {
            if (entry is SPair) {
                val seat = asInt(entry.car)
                val number = asInt(entry.cdr)
                if (seat != null && number != null) map[seat] = number
            }
        }
    }
    return map
}

private fun decodeSnapshot(body: SExpr?): MatchSnapshot? {
    if (body !is SList) return null
    fun num(key: String) = asInt(assocValue(body, key))
    val room = assocValue(body, "room")
    val members = assocValue(body, "members") as? SList ?: return null
    val stageName = (assocValue(body, "stage") as? Sym)?.name ?: return null
    val yourSeat = num("your-seat") ?: return null
    val handNumber = num("hand-number") ?: return null
    val evens = num("evens") ?: return null
    val odds = num("odds") ?: return null
    val target = num("target") ?: return null
    val trickLeader = num("trick-leader") ?: return null
    if (!isName(room)) return null
    val stage = SnapshotStage.entries.firstOrNull { it.id == stageName } ?: return null

    val yourHand = (assocValue(body, "your-hand") as? SList)?.items?.map(::decodeCard) ?: emptyList()

    val trick = mutableListOf<TrickPlay>()
    (assocValue(body, "trick") as? SList)?.items?.forEach { play ->
        val seat = (play as? SPair)?.let { asInt(it.car) }
        if (seat != null) trick.add(TrickPlay(seat, decodeCard(play.cdr)))
    }

    val lastResultRaw = assocValue(body, "last-result")
    val lastResult = if (lastResultRaw is SList) {
        decodeServerExpr(SList(listOf(sym("hand-result"), lastResultRaw)))
    } else {
        null
    }

    val requestRaw = assocValue(body, "request")
    val request = if (requestRaw is SList) decodeServerExpr(requestRaw) else null

    val vote = assocValue(body, "vote")
    val voteSeat = asInt(assocValue(vote, "seat"))
    val voteEmail = assocValue(vote, "email")

    return MatchSnapshot(
        room = memberName(room),
        members = members.items.map(::memberName),
        yourSeat = yourSeat,
        handNumber = handNumber,
        evens = evens,
        odds = odds,
        target = target,
        stage = stage,
        highBid = decodeBidPair(assocValue(body, "high-bid")),
        bidResult = decodeBidPair(assocValue(body, "bid-result")),
        trumpSuit = decodeSuit(assocValue(body, "trump")),
        trumpExposed = assocValue(body, "trump-exposed") == SBool(true),
        yourHand = yourHand,
        trickLeader = trickLeader,
        trick = trick,
        points = decodeSeatMap(assocValue(body, "points")),
        tricks = decodeSeatMap(assocValue(body, "tricks")),
        lastResult = lastResult.takeUnless { it is ServerEvent.Ignored },
        awaiting = asInt(assocValue(body, "awaiting")),
        turnEndsIn = asInt(assocValue(body, "turn-ends-in")),
        request = request.takeUnless { it is ServerEvent.Ignored },
        nextHandIn = num("next-hand-in"),
        handsWon = decodeHandsWon(body),
        vote = if (voteSeat != null && isName(voteEmail)) LostSeat(voteSeat, memberName(voteEmail)) else null,
    )
}

private fun decodeStandings(body: SExpr?): StandingsData? {
    if (body !is SList) return null
    val windowName = (assocValue(body, "window") as? Sym)?.name
    val window = StandingsWindow.entries.firstOrNull { it.wire == windowName } ?: return null

    val youRaw = assocValue(body, "you") as? SList ?: return null
    fun youNum(key: String) = asInt(assocValue(youRaw, key))
    val youName = assocValue(youRaw, "name")
    if (!isName(youName)) return null
    val you = StandingsYou(
        rank = youNum("rank") ?: return null,
        name = memberName(youName),
        named = assocValue(youRaw, "named") == SBool(true),
        points = youNum("points") ?: return null,
        played = youNum("played") ?: return null,
        won = youNum("won") ?: return null,
        handsPlayed = youNum("hands-played") ?: return null,
        handsWon = youNum("hands-won") ?: return null,
    )

    val rowsRaw = assocValue(body, "rows") as? SList ?: return null
    val rows = rowsRaw.items.mapNotNull { entry ->
        if (entry !is SList) return@mapNotNull null
        val rank = asInt(assocValue(entry, "rank")) ?: return@mapNotNull null
        val name = assocValue(entry, "name")
        if (!isName(name)) return@mapNotNull null
        val points = asInt(assocValue(entry, "points")) ?: return@mapNotNull null
        val played = asInt(assocValue(entry, "played")) ?: return@mapNotNull null
        val won = asInt(assocValue(entry, "won")) ?: return@mapNotNull null
        val handsWon = asInt(assocValue(entry, "hands-won")) ?: return@mapNotNull null
        StandingsRow(
            rank = rank,
            name = memberName(name),
            points = points,
            played = played,
            won = won,
            handsWon = handsWon,
            isYou = assocValue(entry, "is-you") == SBool(true),
        )
    }

    return StandingsData(window, you, rows)
}

// --- client commands ---

sealed interface ClientCommand {
    data class ClientHello(val platform: String, val version: Int) : ClientCommand
    /** What the player goes by, as they typed it. Answered with name-set. */
    data class SetName(val typed: String) : ClientCommand
    data class ConnectUser(val email: String, val picUrl: String, val key: String) : ClientCommand
    data class MakeRoom(val hostEmail: String, val roomName: String, val target: Int) : ClientCommand
    data class JoinRoom(val roomName: String, val email: String) : ClientCommand
    data class LeaveRoom(val roomName: String, val email: String) : ClientCommand
    data class KickFromRoom(val roomName: String, val hostEmail: String, val targetEmail: String) : ClientCommand
    data class MakePartner(val roomName: String, val hostEmail: String, val targetEmail: String) : ClientCommand
    data object GetActiveRooms : ClientCommand
    /** Asked with no user behind it, before an invite link offers to join its table. */
    data class RoomStatus(val roomName: String) : ClientCommand
    data object Ping : ClientCommand
    /** Our turn to play is now on screen: the server starts our time again from here, once a turn. */
    data class TurnSeen(val email: String) : ClientCommand
    data class AddBot(val roomName: String, val seat: Int? = null) : ClientCommand
    data class StartGame(val roomName: String) : ClientCommand
    data class PutBid(val email: String, val bid: BidValue) : ClientCommand
    data class SelectTrump(val email: String, val suit: Suit) : ClientCommand
    data class PlayCard(val email: String, val card: CardModel) : ClientCommand
    data class ExposeTrump(val email: String) : ClientCommand
    data class NextHand(val email: String) : ClientCommand
    data class LeaveGame(val email: String) : ClientCommand
    data class Rejoin(val email: String) : ClientCommand
    data class SendEmote(val email: String, val emote: String) : ClientCommand
    data class ReplaceWithBot(val email: String) : ClientCommand
    data class CloseGame(val email: String) : ClientCommand
    data object GetLeaderboard : ClientCommand
    data class GetStandings(val email: String, val window: StandingsWindow = StandingsWindow.WEEK) : ClientCommand

    // Play online: search, give up, or stop waiting and fill the group with bots
    data class FindMatch(val email: String) : ClientCommand
    data class CancelSearch(val email: String) : ClientCommand
    data class PlayBotsNow(val email: String) : ClientCommand
    /** The Android app's diagnostics: a JSON report the server keeps for fixing problems (privacy policy). */
    data class Diagnostics(val report: String) : ClientCommand
}

/** Who is here, and inviting them. The server knows who asks by the connection. */
sealed interface PlayerCommand : ClientCommand {
    /** Whether the app is on screen: invites on a card come only to those who are looking. */
    data class WatchPlayers(val here: Boolean) : PlayerCommand
    data object GetPlayers : PlayerCommand
    data class ListMe(val listed: Boolean) : PlayerCommand
    data class InvitePlayer(val to: String) : PlayerCommand
    data class LeaveInvite(val to: String) : PlayerCommand
    data class DeclineInvite(val invite: Int) : PlayerCommand
    data class SeenLeftInvite(val from: String) : PlayerCommand
    data class BlockPlayer(val id: String) : PlayerCommand
    /** Where this phone's notifications go, and its clock's distance from UTC, so none comes at night. */
    data class PushToken(val token: String, val utcOffsetMinutes: Int, val invites: Boolean, val reminders: Boolean) : PlayerCommand
    data class ForgetPushToken(val token: String) : PlayerCommand
}

private fun message(head: String, vararg args: SExpr): String =
    writeSExpr(SList(listOf<SExpr>(sym(head)) + args))

fun encodeCommand(command: ClientCommand): String = when (command) {
    is ClientCommand.ClientHello -> message("client-hello", SStr(command.platform), SNum(command.version))
    is ClientCommand.SetName -> message("set-name", SStr(command.typed))
    is ClientCommand.ConnectUser -> message("connect-user", SStr(command.email), SStr(command.picUrl), SStr(command.key))
    is ClientCommand.MakeRoom ->
        message("make-room", SStr(command.hostEmail), SStr(command.roomName), SNum(command.target))
    is ClientCommand.JoinRoom -> message("join-room", SStr(command.roomName), SStr(command.email))
    is ClientCommand.LeaveRoom -> message("leave-room", SStr(command.roomName), SStr(command.email))
    is ClientCommand.MakePartner ->
        message("make-partner", SStr(command.roomName), SStr(command.hostEmail), SStr(command.targetEmail))
    is ClientCommand.KickFromRoom ->
        message("kick-from-room", SStr(command.roomName), SStr(command.hostEmail), SStr(command.targetEmail))
    ClientCommand.GetActiveRooms -> message("get-active-rooms")
    is ClientCommand.RoomStatus -> message("room-status", SStr(command.roomName))
    ClientCommand.Ping -> message("ping")
    is ClientCommand.TurnSeen -> message("turn-seen", SStr(command.email))
    is ClientCommand.AddBot -> if (command.seat == null) {
        message("add-bot-to-room", SStr(command.roomName))
    } else {
        message("add-bot-to-room", SStr(command.roomName), SNum(command.seat.toDouble()))
    }
    is ClientCommand.StartGame -> message("start-game", SStr(command.roomName))
    is ClientCommand.PutBid -> message(
        "put-bid",
        SStr(command.email),
        when (val bid = command.bid) {
            BidValue.Pass -> sym("pass")
            is BidValue.Amount -> SNum(bid.value)
        },
    )
    is ClientCommand.SelectTrump ->
        message("selected-trump", SStr(command.email), sym(SUIT_TO_SERVER.getValue(command.suit)))
    is ClientCommand.PlayCard -> message("card-played", SStr(command.email), encodeCard(command.card))
    is ClientCommand.ExposeTrump -> message("card-played", SStr(command.email), sym("expose-trump"))
    is ClientCommand.NextHand -> message("next-hand", SStr(command.email))
    is ClientCommand.LeaveGame -> message("leave-game", SStr(command.email))
    is ClientCommand.Rejoin -> message("rejoin", SStr(command.email))
    is ClientCommand.SendEmote -> message("emote", SStr(command.email), sym(command.emote))
    is ClientCommand.ReplaceWithBot -> message("replace-with-bot", SStr(command.email))
    is ClientCommand.CloseGame -> message("close-game", SStr(command.email))
    ClientCommand.GetLeaderboard -> message("get-leaderboard")
    is ClientCommand.GetStandings -> message("get-standings", SStr(command.email), sym(command.window.wire))
    is ClientCommand.FindMatch -> message("find-match", SStr(command.email))
    is ClientCommand.CancelSearch -> message("cancel-search", SStr(command.email))
    is ClientCommand.PlayBotsNow -> message("play-bots-now", SStr(command.email))
    is ClientCommand.Diagnostics -> message("diagnostics", SStr(command.report))
    is PlayerCommand.WatchPlayers -> message("watch-players", SBool(command.here))
    PlayerCommand.GetPlayers -> message("get-players")
    is PlayerCommand.ListMe -> message("list-me", SBool(command.listed))
    is PlayerCommand.InvitePlayer -> message("invite-player", SStr(command.to))
    is PlayerCommand.LeaveInvite -> message("leave-invite", SStr(command.to))
    is PlayerCommand.DeclineInvite -> message("decline-invite", SNum(command.invite))
    is PlayerCommand.SeenLeftInvite -> message("seen-left-invite", SStr(command.from))
    is PlayerCommand.BlockPlayer -> message("block-player", SStr(command.id))
    is PlayerCommand.PushToken -> message("push-token", SStr(command.token), SNum(command.utcOffsetMinutes), SBool(command.invites), SBool(command.reminders))
    is PlayerCommand.ForgetPushToken -> message("forget-push-token", SStr(command.token))
}
