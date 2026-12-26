// The table in words, for a screen reader. No glyphs and no abbreviations, which one reads out badly or not at all.
package dev.synth.core

val Rank.spoken: String
    get() = when (this) {
        Rank.J -> "Jack"
        Rank.Q -> "Queen"
        Rank.K -> "King"
        Rank.A -> "Ace"
        else -> id
    }

val CardModel.spoken: String get() = "${rank.spoken} of ${suit.id}"

private val SUIT_MARK = Regex("[♠♥♦♣] ")

/** Why [card] can't be played now, "Playable", or null while cards aren't being played at all. */
fun spokenCardState(model: GameModel, card: CardModel): String? =
    if (model.pendingRequest is PendingRequest.Play && isLegalPlay(model, card)) "Playable"
    else unplayableReason(model)?.replace(SUIT_MARK, "")

/** The server's reactions in words. */
fun spokenEmote(id: String): String = when (id) {
    "nice" -> "Thumbs up"
    "think" -> "Thinking"
    "laugh" -> "Laughing"
    "fire" -> "On fire"
    else -> id.replaceFirstChar(Char::uppercase)
}

/** The seats as we sit: the partner is opposite. */
fun spokenSeat(seat: PlayerIndex): String = when (seat) {
    0 -> "you"
    1 -> "on your right"
    2 -> "your partner"
    else -> "on your left"
}

/** How the bidding or the trick stands. */
fun spokenTable(model: GameModel): String {
    val bidder = model.highBidder
    return when {
        choosingTrump(model) ->
            "${playerWord(model, model.bidWinner ?: 0)} won the bid at ${model.finalBid}. Trump is being chosen"
        model.phase != GamePhase.PLAYING && model.phase != GamePhase.CHOOSING_TRUMP -> if (bidder == null) "No bids yet" else "The bid is ${model.currentBid}, by ${if (bidder == 0) "you" else playerWord(model, bidder)}"
        model.playedCards.isEmpty() -> "No cards on the table"
        else -> "On the table: " + model.playedCards.joinToString(", ") { "${playerWord(model, it.playerIndex)}, ${it.card.spoken}" }
    }
}

private fun playerWord(model: GameModel, seat: PlayerIndex): String =
    if (seat == 0) "You" else model.seatNames?.getOrNull(seat) ?: "Seat $seat"

fun spokenMatch(us: Int, them: Int): String = "The match: you ${signed(us)}, them ${signed(them)}"

private fun score(us: Int, them: Int): String = "${signed(us)} to ${signed(them)}"
private fun signed(points: Int): String = if (points < 0) "minus ${-points}" else "$points"

/**
 * What a screen reader says as the game goes. The others' bids and cards wait to be said together, when it's our
 * turn or the trick is over: one at a time they would talk over each other and over the player.
 */
class Narrator {
    private val heard = mutableListOf<String>()

    /** What to say now that [action] took the game from [before] to [after], or null for nothing yet. */
    fun tell(action: GameAction, before: GameModel, after: GameModel): String? {
        val name = { seat: PlayerIndex -> playerWord(after, seat) }
        when (action) {
            is GameAction.HandDealt -> return if (after.hand.size == action.cards.size) say("New hand.") else null
            is GameAction.BidPlaced -> if (action.playerIndex != 0) {
                val bid = action.bid
                heard += name(action.playerIndex) + if (bid is BidValue.Amount) " bids ${bid.value}." else " passes."
            }
            is GameAction.BidWon -> return say("${name(action.playerIndex)} won the bid at ${action.bid}.")
            is GameAction.TrumpRevealed ->
                return say("Trump is ${action.suit.id}, shown by ${if (action.playerIndex == 0) "you" else name(action.playerIndex)}.")
            is GameAction.CardPlayed -> if (action.playerIndex != 0) heard += "${name(action.playerIndex)}, ${action.card.spoken}."
            is GameAction.RequestReceived -> return say(turn(action.request, after))
            is GameAction.TrickEnded -> action.winner?.let { winner ->
                return say("${name(winner)} ${if (winner == 0) "take" else "takes"} the trick, ${points(action.points)}.")
            }
            is GameAction.HandResult -> {
                val ours = action.bidder % 2 == 0
                val took = if (ours) after.score else after.theirScore
                return say(
                    "Hand over. ${name(action.bidder)} bid ${action.bid} and took $took: ${if (action.made) "made" else "set"}. " +
                        "${spokenMatch(action.us, action.them)}.",
                )
            }
            is GameAction.MatchOver ->
                return say("${if (action.winner == MatchSide.US) "You win the match" else "Match lost"}, ${score(action.us, action.them)}.")
            is GameAction.SearchUpdated -> {
                val found = after.search?.found ?: 1
                if (found > 1 && found != before.search?.found) return "$found of 4 players found."
            }
            is GameAction.SnapshotRestored -> if (!action.correction) {
                heard.clear()
                return "Back at the table."
            }
            is GameAction.MembersChanged -> if (after.phase == GamePhase.LOBBY && !after.online && before.members.isNotEmpty()) {
                val came = (after.members - before.members.toSet()).map { "${memberDisplayName(it, after.members, after.names)} sits down." }
                val left = (before.members - after.members.toSet()).map { "${memberDisplayName(it, before.members, before.names)} left the table." }
                return (came + left).joinToString(" ").ifEmpty { null }
            }
            is GameAction.HandReset, is GameAction.RoomLeft -> heard.clear()
            is GameAction.PhaseChanged -> if (action.phase == GamePhase.IDLE) heard.clear()
            else -> Unit
        }
        return null
    }

    private fun say(what: String): String {
        val all = (heard + what).joinToString(" ")
        heard.clear()
        return all
    }

    private fun points(n: Int) = if (n == 1) "1 point" else "$n points"

    private fun turn(request: PendingRequest, model: GameModel): String = when (request) {
        is PendingRequest.Bid -> "Your turn to bid, ${request.minBid} or more."
        PendingRequest.Trump -> "Choose trump."
        is PendingRequest.Play -> {
            val held = model.hand.firstOrNull { !isLegalPlay(model, it) }?.let { spokenCardState(model, it) }
            listOfNotNull("Your turn.", held?.let { "$it." }, "You can reveal trump.".takeIf { canExposeTrump(model) }).joinToString(" ")
        }
    }
}
