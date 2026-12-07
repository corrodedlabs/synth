package dev.synth.core

import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.channels.ReceiveChannel
import kotlinx.coroutines.test.runTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNull
import kotlin.test.assertTrue

// The web's checkTable is covered by the Playwright check of invite links.

private class AnsweringSocket(private val answers: List<String>) : GameSocket {
    private val frames = Channel<String>(Channel.UNLIMITED)
    val sent = mutableListOf<String>()
    var closed = false

    override val incoming: ReceiveChannel<String> get() = frames
    override val isOpen: Boolean get() = !closed

    override fun send(text: String) {
        sent.add(text)
        answers.forEach { frames.trySend(it) }
    }

    override fun close() {
        closed = true
    }

    override fun drop() {
        closed = true
        frames.close()
    }
}

class TableCheckTest {
    @Test
    fun asksAboutTheTableAndReadsTheAnswer() = runTest {
        val socket = AnsweringSocket(listOf("(room-status \"other\" open 1 6)", "(room-status \"Asha's table\" open 3 2)"))
        val status = checkTable({ socket }, "ws://test", "Asha's table")
        assertEquals(TableStatus(TableState.OPEN, 3), status)
        assertEquals(listOf("(room-status \"Asha's table\")"), socket.sent)
        assertTrue(socket.closed, "the asking connection is closed again")
    }

    @Test
    fun aServerThatSaysNothingInTimeGivesNoAnswer() = runTest {
        val socket = AnsweringSocket(emptyList())
        assertNull(checkTable({ socket }, "ws://test", "t", timeoutMs = 1_000))
        assertTrue(socket.closed)
    }

    @Test
    fun aServerThatCannotBeReachedGivesNoAnswer() = runTest {
        assertNull(checkTable({ throw SocketError("down") }, "ws://test", "t"))
    }

    @Test
    fun saysWhyATableCannotBeJoined() {
        assertEquals("“T” is full. Play online, or open a table of your own.", unavailableNote("T", TableState.FULL))
        assertEquals(
            "The match at “T” has finished. Play online, or open a table of your own.",
            unavailableNote("T", TableState.FINISHED),
        )
        assertEquals("“T” isn't open any more. Play online, or open a table of your own.", unavailableNote("T", TableState.GONE))
        assertEquals("One seat left", seatsNote(3))
        assertEquals("3 seats free", seatsNote(1))
    }
}
