package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals

class ScrubTest {
    @Test
    fun `player ids and table names go`() {
        assertEquals(
            "protocol: unknown command ([player] [player]) at \"[table]\"",
            scrubPlayers("protocol: unknown command (asha-x1y2z3@game.local bot-3-ab@game.local) at \"Asha's table #a1b\""),
        )
    }

    @Test
    fun `our own name, id and key go, as whole words`() {
        assertEquals("[player] sent [player] with banana", scrubPlayers("An sent x1y2z3 with banana", listOf("an", "x1y2z3", null, "")))
        assertEquals("hello [player]!", scrubPlayers("hello അനു!", listOf("അനു")))
    }

    @Test
    fun `an ordinary error stays readable`() {
        val message = "size 0 must be greater than zero."
        assertEquals(message, scrubPlayers(message, listOf("Asha", "x1y2z3")))
    }

    @Test
    fun `names in any script go, as whole words`() {
        val names = listOf("മീര", "अनिल", "李小龙", "👩🏽‍🚀", "محمد علی", "José")
        assertEquals(
            "[player], [player] and 和[player]在, [player]! [player] [player]",
            scrubPlayers("മീര, अनिल and 和李小龙在, 👩🏽‍🚀! محمد علی Jose\u0301", names),
        )
        // other words that only begin or end the same
        assertEquals("മീരയും अनिला", scrubPlayers("മീരയും अनिला", names))
        assertEquals("[player] left", scrubPlayers("An Li left", listOf("An", "An Li")))
    }

    @Test
    fun `long table names and the messages that hold names go whole`() {
        val family = "👨‍👩‍👧‍👦"
        assertEquals("[table] (2)", scrubPlayers("${family.repeat(20)}'s table #a1b (2)"))
        assertEquals("bad message: (player-names …)", scrubPlayers("bad message: (player-names ((\"x-a1b2c3@game.local\" \"മീര\")))"))
        assertEquals("(set-name …)", scrubPlayers("(set-name \"Asha\")"))
    }
}
