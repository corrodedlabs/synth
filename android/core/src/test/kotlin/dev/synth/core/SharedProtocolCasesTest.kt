package dev.synth.core

import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonNull
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.buildJsonObject
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import java.io.File
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

// The same cases run against the TS decoder in app/src/net/protocol.shared.test.ts.
// The file's "about" field describes the format. Gradle runs tests in android/core.
class SharedProtocolCasesTest {
    private val cases = Json.parseToJsonElement(File("../../app/test-data/protocol-cases.json").readText())
        .jsonObject.getValue("cases").jsonArray.map { it.jsonObject }

    @Test
    fun `every shared case decodes to its expected form`() {
        val failures = cases.mapNotNull { case ->
            val wire = case.getValue("wire").jsonPrimitive.content
            val expected = case.getValue("expected")
            val actual = decodeServerEvent(wire)?.let(::jsonForm) ?: JsonNull
            if (actual == expected) null else "$wire\n  expected $expected\n  actual   $actual"
        }
        assertEquals(emptyList(), failures, failures.joinToString("\n"))
    }

    @Test
    fun `the cases cover every event with a wire form`() {
        // Disconnected is raised by the socket, not sent by the server.
        val tags = ServerEvent::class.java.permittedSubclasses
            .flatMap { if (it.isSealed) it.permittedSubclasses.toList() else listOf(it) }
            .map { it.simpleName }.toSet() - "Disconnected"
        assertTrue(tags.size > 30, "reflection found only $tags")
        val covered = cases.mapNotNull { (it["expected"] as? JsonObject)?.get("_tag")?.jsonPrimitive?.content }.toSet()
        assertEquals(emptySet(), tags - covered)
        assertEquals(emptySet(), covered - tags)
    }

    private fun str(value: String?) = JsonPrimitive(value)
    private fun num(value: Int?) = JsonPrimitive(value)
    private fun strings(values: List<String>) = JsonArray(values.map(::str))
    private fun seatMap(map: Map<Int, Int>) = JsonObject(map.entries.associate { (k, v) -> k.toString() to num(v) })
    private fun cards(values: List<CardModel>) = JsonArray(values.map(::cardForm))

    private fun cardForm(card: CardModel) = JsonObject(
        mapOf("id" to str(card.id), "suit" to str(card.suit.id), "rank" to str(card.rank.id))
    )

    private fun bidPair(pair: BidPair?): JsonElement =
        if (pair == null) JsonNull else JsonObject(mapOf("value" to num(pair.value), "seat" to num(pair.seat)))

    private fun handsWon(value: HandsWon?): JsonElement? =
        value?.let { JsonObject(mapOf("evens" to num(it.evens), "odds" to num(it.odds))) }

    private fun tagged(tag: String, vararg fields: Pair<String, JsonElement?>) = buildJsonObject {
        put("_tag", str(tag))
        for ((key, value) in fields) if (value != null) put(key, value) // an optional field, left out
    }

    private fun jsonForm(event: ServerEvent): JsonElement = when (event) {
        ServerEvent.SessionReplaced -> tagged("SessionReplaced")
        is ServerEvent.TableName -> tagged("TableName", "name" to str(event.name))
        is ServerEvent.NameSet -> tagged("NameSet", "name" to str(event.name))
        is ServerEvent.PlayerNames -> tagged("PlayerNames", "names" to JsonArray(event.names.map { strings(it.toPair().toList()) }))
        ServerEvent.RoomCreated -> tagged("RoomCreated")
        ServerEvent.RoomJoined -> tagged("RoomJoined")
        ServerEvent.RoomLeft -> tagged("RoomLeft")
        ServerEvent.RoomClosed -> tagged("RoomClosed")
        is ServerEvent.RoomStatus -> tagged(
            "RoomStatus",
            "roomName" to str(event.roomName),
            "state" to str(event.state.wire),
            "seated" to num(event.seated),
            "target" to num(event.target),
        )
        ServerEvent.RemovedFromRoom -> tagged("RemovedFromRoom")
        is ServerEvent.ActiveRooms -> tagged(
            "ActiveRooms",
            "rooms" to JsonArray(
                event.rooms.map {
                    JsonObject(
                        mapOf(
                            "host" to str(it.host),
                            "name" to str(it.name),
                            "members" to strings(it.members),
                            "target" to num(it.target),
                        )
                    )
                }
            ),
        )
        is ServerEvent.StartGameFailed -> tagged("StartGameFailed", "reason" to str(event.reason), "away" to event.away?.let(::strings))
        is ServerEvent.RoomMembers -> tagged(
            "RoomMembers",
            "members" to strings(event.members),
            "target" to event.target?.let(::num),
            "seats" to event.seats?.let { seats -> JsonArray(seats.map(::str)) },
            "away" to event.away?.let(::strings),
        )
        ServerEvent.GameStarted -> tagged("GameStarted")
        ServerEvent.GameAborted -> tagged("GameAborted")
        is ServerEvent.HandDealt -> tagged("HandDealt", "cards" to cards(event.cards))
        is ServerEvent.Turn -> tagged("Turn", "playerIndex" to num(event.playerIndex))
        is ServerEvent.BidRequested -> tagged("BidRequested", "minBid" to num(event.minBid))
        is ServerEvent.BidPlaced -> tagged(
            "BidPlaced",
            "playerIndex" to num(event.playerIndex),
            "bid" to when (val bid = event.bid) {
                BidValue.Pass -> str("pass")
                is BidValue.Amount -> num(bid.value)
            },
        )
        is ServerEvent.BidResult -> tagged("BidResult", "bid" to num(event.bid), "playerIndex" to num(event.playerIndex))
        ServerEvent.ChooseTrumpRequested -> tagged("ChooseTrumpRequested")
        is ServerEvent.TrumpSelected -> tagged("TrumpSelected", "suit" to event.suit?.let { str(it.id) })
        is ServerEvent.CardPlayed -> tagged("CardPlayed", "playerIndex" to num(event.playerIndex), "card" to cardForm(event.card))
        is ServerEvent.TrumpExposed -> tagged("TrumpExposed", "playerIndex" to num(event.playerIndex), "suit" to str(event.suit.id))
        is ServerEvent.PlayRequested -> tagged(
            "PlayRequested",
            "cardsPlayed" to cards(event.cardsPlayed),
            "trumpSuit" to str(event.trumpSuit?.id),
            "firstSuit" to str(event.firstSuit?.id),
        )
        is ServerEvent.PointsWon -> tagged("PointsWon", "points" to seatMap(event.points))
        is ServerEvent.HandResult -> tagged(
            "HandResult",
            "hand" to num(event.hand),
            "bidder" to num(event.bidder),
            "bid" to num(event.bid),
            "made" to JsonPrimitive(event.made),
            "delta" to num(event.delta),
            "evens" to num(event.evens),
            "odds" to num(event.odds),
            "target" to num(event.target),
            "handsWon" to handsWon(event.handsWon),
        )
        is ServerEvent.MatchOver -> tagged(
            "MatchOver",
            "winner" to str(event.winner.id),
            "evens" to num(event.evens),
            "odds" to num(event.odds),
            "hands" to num(event.hands),
            "handsWon" to handsWon(event.handsWon),
        )
        is ServerEvent.PlayerDisconnected -> tagged(
            "PlayerDisconnected",
            "email" to str(event.email),
            "graceSeconds" to num(event.graceSeconds),
        )
        is ServerEvent.PlayerReconnected -> tagged("PlayerReconnected", "email" to str(event.email))
        is ServerEvent.EmotePlayed -> tagged("EmotePlayed", "seat" to num(event.seat), "emote" to str(event.emote))
        is ServerEvent.TurnTimer -> tagged("TurnTimer", "seat" to num(event.seat), "seconds" to num(event.seconds))
        is ServerEvent.TimedOut -> tagged("TimedOut", "seat" to num(event.seat))
        is ServerEvent.SeatAbandoned -> tagged("SeatAbandoned", "seat" to num(event.seat), "email" to str(event.email))
        is ServerEvent.SeatReplaced -> tagged(
            "SeatReplaced",
            "seat" to num(event.seat),
            "email" to str(event.email),
            "members" to strings(event.members),
        )
        is ServerEvent.GameSnapshot -> tagged("GameSnapshot", "snapshot" to snapshotForm(event.snapshot))
        is ServerEvent.NoRunningGame -> tagged("NoRunningGame", "replaced" to JsonPrimitive(true).takeIf { event.replaced })
        is ServerEvent.Leaderboard -> tagged(
            "Leaderboard",
            "rows" to JsonArray(
                event.rows.map {
                    JsonObject(mapOf("name" to str(it.name), "played" to num(it.played), "won" to num(it.won)))
                }
            ),
        )
        is ServerEvent.Standings -> tagged(
            "Standings",
            "standings" to JsonObject(
                mapOf(
                    "window" to str(event.standings.window.wire),
                    "you" to JsonObject(
                        mapOf(
                            "rank" to num(event.standings.you.rank),
                            "name" to str(event.standings.you.name),
                            "named" to JsonPrimitive(event.standings.you.named),
                            "points" to num(event.standings.you.points),
                            "played" to num(event.standings.you.played),
                            "won" to num(event.standings.you.won),
                            "handsPlayed" to num(event.standings.you.handsPlayed),
                            "handsWon" to num(event.standings.you.handsWon),
                        )
                    ),
                    "rows" to JsonArray(
                        event.standings.rows.map {
                            JsonObject(
                                mapOf(
                                    "rank" to num(it.rank),
                                    "name" to str(it.name),
                                    "points" to num(it.points),
                                    "played" to num(it.played),
                                    "won" to num(it.won),
                                    "handsWon" to num(it.handsWon),
                                    "isYou" to JsonPrimitive(it.isYou),
                                )
                            )
                        }
                    ),
                )
            ),
        )
        is ServerEvent.SearchStatus -> tagged(
            "SearchStatus",
            "found" to num(event.found),
            "names" to strings(event.names),
            "members" to strings(event.members),
            "secondsLeft" to num(event.secondsLeft),
        )
        ServerEvent.SearchCancelled -> tagged("SearchCancelled")
        is ServerEvent.ServerError -> tagged("ServerError", "message" to str(event.message))
        is ServerEvent.ProtocolOk -> tagged("ProtocolOk", "version" to num(event.version))
        is ServerEvent.UpdateRequired -> tagged("UpdateRequired", "minVersion" to num(event.minVersion))
        ServerEvent.Disconnected -> tagged("Disconnected")
        ServerEvent.UserConnected -> tagged("UserConnected")
        ServerEvent.LeaveAnswered -> tagged("LeaveAnswered")
        is PlayerEvent.PlayersOnline -> tagged("PlayersOnline", "count" to num(event.count))
        is PlayerEvent.Players -> tagged(
            "Players",
            "you" to (event.you?.let {
                JsonObject(mapOf("id" to str(it.id), "name" to str(it.name), "listed" to JsonPrimitive(it.listed)))
            } ?: JsonNull),
            "players" to JsonArray(event.players.map {
                JsonObject(mapOf(
                    "id" to str(it.id), "name" to str(it.name), "status" to str(it.status.wire), "ago" to num(it.ago),
                    "together" to JsonPrimitive(it.together), "invited" to JsonPrimitive(it.invited),
                ))
            }),
        )
        is PlayerEvent.Listed -> tagged("Listed", "listed" to JsonPrimitive(event.listed))
        is PlayerEvent.InviteResult -> tagged("InviteResult", "to" to str(event.to), "result" to str(event.result))
        is PlayerEvent.InviteAnswer -> tagged("InviteAnswer", "id" to str(event.id), "answer" to str(event.answer))
        is PlayerEvent.Invited -> tagged(
            "Invited", "invite" to num(event.invite), "id" to str(event.id), "name" to str(event.name),
            "table" to str(event.table), "seated" to num(event.seated), "target" to num(event.target),
            "seconds" to num(event.seconds),
        )
        is PlayerEvent.InviteOver -> tagged("InviteOver", "invite" to num(event.invite))
        is PlayerEvent.LeftInvites -> tagged("LeftInvites", "invites" to JsonArray(event.invites.map {
            JsonObject(mapOf("id" to str(it.id), "name" to str(it.name), "status" to str(it.status.wire), "ago" to num(it.ago)))
        }))
        is PlayerEvent.PlayerBlocked -> tagged("PlayerBlocked", "id" to str(event.id))
        is ServerEvent.Ignored -> tagged("Ignored", "raw" to str(event.raw))
    }

    private fun snapshotForm(s: MatchSnapshot) = JsonObject(
        listOfNotNull(
            "room" to str(s.room),
            "members" to strings(s.members),
            "yourSeat" to num(s.yourSeat),
            "handNumber" to num(s.handNumber),
            "evens" to num(s.evens),
            "odds" to num(s.odds),
            "target" to num(s.target),
            "stage" to str(s.stage.id),
            "highBid" to bidPair(s.highBid),
            "bidResult" to bidPair(s.bidResult),
            "trumpSuit" to str(s.trumpSuit?.id),
            "trumpExposed" to JsonPrimitive(s.trumpExposed),
            "yourHand" to cards(s.yourHand),
            "trickLeader" to num(s.trickLeader),
            "trick" to JsonArray(
                s.trick.map { JsonObject(mapOf("seat" to num(it.seat), "card" to cardForm(it.card))) }
            ),
            "points" to seatMap(s.points),
            "tricks" to seatMap(s.tricks),
            "lastResult" to (s.lastResult?.let(::jsonForm) ?: JsonNull),
            "awaiting" to num(s.awaiting),
            "turnEndsIn" to num(s.turnEndsIn),
            "request" to (s.request?.let(::jsonForm) ?: JsonNull),
            s.nextHandIn?.let { "nextHandIn" to num(it) },
            handsWon(s.handsWon)?.let { "handsWon" to it },
            s.vote?.let { "vote" to JsonObject(mapOf("seat" to num(it.seat), "email" to str(it.email))) },
        ).toMap()
    )
}
