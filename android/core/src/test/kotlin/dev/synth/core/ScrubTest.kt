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
}
