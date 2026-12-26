package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals

class ScoresTest {
    @Test
    fun `a score below zero has a true minus sign, and no dash beside it`() {
        assertEquals("0 : −1", scorePair(0, -1))
        assertEquals("−2 : 0", scorePair(-2, 0))
        assertEquals("−12 : −10", scorePair(-12, -10))
        assertEquals("6 : 4", scorePair(6, 4))
    }
}
