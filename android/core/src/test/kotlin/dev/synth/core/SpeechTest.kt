package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNull

class SpeechTest {
    private fun card(suit: Suit, rank: Rank) = CardModel("${suit.id}-${rank.id}", suit, rank)
    private val jack = card(Suit.HEARTS, Rank.J)
    private val nine = card(Suit.CLUBS, Rank.NINE)
    private val table = GameModel(
        phase = GamePhase.PLAYING,
        members = listOf("ben-q1w2e3@game.local", "bot-1", "bot-3", "asha-q1w2e3@game.local"),
        seatNames = listOf("asha", "Mira", "ben", "Tara"),
        hand = listOf(jack, nine),
    )

    // Plays the actions through the reducer, as GameController does, and collects what is said.
    private fun Narrator.hear(start: GameModel, vararg actions: GameAction): List<String> {
        var model = start
        return actions.mapNotNull { action ->
            val before = model
            model = gameReducer(model, action)
            tell(action, before, model)
        }
    }

    @Test
    fun `a card says its name and why it can't be played`() {
        assertEquals("Jack of hearts", jack.spoken)
        assertEquals("10 of spades", card(Suit.SPADES, Rank.TEN).spoken)
        assertEquals("Wait for your turn", spokenCardState(table, jack))
        val asked = table.copy(pendingRequest = PendingRequest.Play(Suit.CLUBS, null))
        assertEquals("Must follow Clubs", spokenCardState(asked, jack))
        assertEquals("Playable", spokenCardState(asked, nine))
        assertNull(spokenCardState(table.copy(phase = GamePhase.BIDDING), jack))
    }

    @Test
    fun `the table says how the bidding and the trick stand`() {
        val bidding = table.copy(phase = GamePhase.BIDDING)
        assertEquals("No bids yet", spokenTable(bidding))
        assertEquals("The bid is 16, by you", spokenTable(bidding.copy(highBidder = 0, currentBid = 16)))
        assertEquals("The bid is 17, by Mira", spokenTable(bidding.copy(highBidder = 1, currentBid = 17)))
        assertEquals(
            "You won the bid at 17. Trump is being chosen",
            spokenTable(table.copy(phase = GamePhase.CHOOSING_TRUMP, bidWinner = 0, finalBid = 17)),
        )
        assertEquals("No cards on the table", spokenTable(table))
        assertEquals(
            "On the table: Tara, Ace of clubs, You, 9 of clubs",
            spokenTable(table.copy(playedCards = listOf(PlayedCardModel(card(Suit.CLUBS, Rank.A), 3), PlayedCardModel(nine, 0)))),
        )
    }

    @Test
    fun `trump is being chosen only until its chooser plays`() {
        val dealt = Rank.entries.map { card(Suit.HEARTS, it) }
        val choosing = table.copy(phase = GamePhase.CHOOSING_TRUMP, bidWinner = 1, finalBid = 17, activePlayer = 1)
        assertEquals("choosing trump", turnWord(choosing))
        assertEquals("Mira won the bid at 17. Trump is being chosen", spokenTable(choosing))

        // The phase stays until our own first play. The others already play: first another player than the bidder...
        val ledByTara = choosing.copy(activePlayer = 3)
        assertEquals("playing", turnWord(ledByTara))
        assertEquals("No cards on the table", spokenTable(ledByTara))
        // ...or the bidder too, who leads once the last four cards are dealt.
        val ledByMira = choosing.copy(hand = dealt, playedCards = listOf(PlayedCardModel(card(Suit.CLUBS, Rank.A), 3)))
        assertEquals("playing", turnWord(ledByMira))
        assertEquals("On the table: Tara, Ace of clubs", spokenTable(ledByMira))
    }

    @Test
    fun `the others' cards are said together at our turn`() {
        val said = Narrator().hear(
            table,
            GameAction.CardPlayed(card(Suit.CLUBS, Rank.A), 1),
            GameAction.CardPlayed(card(Suit.CLUBS, Rank.K), 2),
            GameAction.RequestReceived(PendingRequest.Play(Suit.CLUBS, null)),
            GameAction.CardPlayed(nine, 0),
            GameAction.CardPlayed(card(Suit.CLUBS, Rank.SEVEN), 3),
            GameAction.TrickEnded(0, 3),
        )
        assertEquals(
            listOf(
                "Mira, Ace of clubs. ben, King of clubs. Your turn. Must follow Clubs.",
                "Tara, 7 of clubs. You take the trick, 3 points.",
            ),
            said,
        )
    }

    @Test
    fun `the auction is said at our turn and when it's won`() {
        val said = Narrator().hear(
            table.copy(phase = GamePhase.BIDDING),
            GameAction.BidPlaced(1, BidValue.Amount(16)),
            GameAction.BidPlaced(2, BidValue.Pass),
            GameAction.RequestReceived(PendingRequest.Bid(17)),
            GameAction.BidPlaced(0, BidValue.Pass),
            GameAction.BidWon(1, 16),
        )
        assertEquals(listOf("Mira bids 16. ben passes. Your turn to bid, 17 or more.", "Mira won the bid at 16."), said)
    }

    @Test
    fun `trump can be revealed when we can't follow`() {
        val said = Narrator().hear(
            table,
            GameAction.RequestReceived(PendingRequest.Play(Suit.SPADES, null)),
            GameAction.TrumpRevealed(Suit.HEARTS, 0),
        )
        assertEquals(listOf("Your turn. You can reveal trump.", "Trump is hearts, shown by you."), said)
    }

    @Test
    fun `results say who bid, what they took and the match`() {
        val said = Narrator().hear(
            table.copy(score = 18, theirScore = 10),
            GameAction.HandResult(1, 16, false, 1, -1, 2),
            GameAction.MatchOver(MatchSide.US, 2, -1, 2),
        )
        assertEquals(
            listOf("Hand over. Mira bid 16 and took 10: set. The match: you 1, them minus 1.", "You win the match, 2 to minus 1."),
            said,
        )
    }

    @Test
    fun `the match's score is said without signs`() {
        assertEquals("The match: you 0, them minus 1", spokenMatch(0, -1))
        assertEquals("The match: you minus 12, them 10", spokenMatch(-12, 10))
    }

    @Test
    fun `an unfinished hand is not told after a new deal or a return`() {
        val narrator = Narrator()
        narrator.hear(table, GameAction.CardPlayed(card(Suit.CLUBS, Rank.A), 1), GameAction.HandReset)
        assertEquals(listOf("Your turn."), narrator.hear(table, GameAction.RequestReceived(PendingRequest.Play(null, null))))
        narrator.hear(table, GameAction.CardPlayed(card(Suit.CLUBS, Rank.A), 1))
        assertEquals(listOf("Back at the table."), narrator.hear(table, GameAction.SnapshotRestored(table)))
        assertEquals(emptyList(), narrator.hear(table, GameAction.SnapshotRestored(table, correction = true)))
    }

    @Test
    fun `the lobby says who comes and goes`() {
        val lobby = GameModel(phase = GamePhase.LOBBY, members = listOf("asha-q1w2e3@game.local"))
        val said = Narrator().hear(
            lobby,
            GameAction.MembersChanged(listOf("bot-1", "asha-q1w2e3@game.local")),
            GameAction.MembersChanged(listOf("asha-q1w2e3@game.local")),
        )
        assertEquals(listOf("Mira sits down.", "Mira left the table."), said)
    }
}
