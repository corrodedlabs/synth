package dev.synth.app

import dev.synth.core.SocketError
import java.util.concurrent.LinkedBlockingQueue
import kotlin.coroutines.CoroutineContext
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFailsWith
import kotlin.test.assertFalse
import kotlin.test.assertTrue
import kotlinx.coroutines.CoroutineDispatcher
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Runnable
import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import okhttp3.Response
import okhttp3.WebSocket
import okhttp3.WebSocketListener
import okhttp3.mockwebserver.MockResponse
import okhttp3.mockwebserver.MockWebServer
import okhttp3.mockwebserver.SocketPolicy

/** The app's connection, against a real WebSocket server on this computer. */
class SocketTest {
    private val server = MockWebServer()
    private val heard = Channel<String>(Channel.UNLIMITED)
    private val sockets = Channel<WebSocket>(Channel.UNLIMITED)
    private val url get() = server.url("/test").toString().replace("http:", "ws:")

    private fun answers() = server.enqueue(MockResponse().withWebSocketUpgrade(object : WebSocketListener() {
        override fun onOpen(webSocket: WebSocket, response: Response) { sockets.trySend(webSocket) }
        override fun onMessage(webSocket: WebSocket, text: String) { heard.trySend(text) }
        override fun onClosing(webSocket: WebSocket, code: Int, reason: String) {
            heard.trySend("closed")
            webSocket.close(code, null)
        }
        override fun onFailure(webSocket: WebSocket, t: Throwable, response: Response?) { heard.trySend("cut") }
    }))

    private fun check(body: suspend () -> Unit) = runBlocking { withTimeout(30_000) { body() } }

    @AfterTest
    fun stop() = runCatching { server.shutdown() }.let { }

    @Test
    fun `messages go both ways, in order`() = check {
        answers()
        val socket = OkHttpSocketFactory().connect(url)
        assertTrue(socket.isOpen)
        socket.send("(ping)")
        socket.send("(set-name \"മീര\")")
        assertEquals("(ping)", heard.receive())
        assertEquals("(set-name \"മീര\")", heard.receive())
        val theirs = sockets.receive()
        theirs.send("pong")
        theirs.send("(hand)")
        assertEquals("pong", socket.incoming.receive())
        assertEquals("(hand)", socket.incoming.receive())
        socket.close()
    }

    @Test
    fun `what was sent before closing still arrives`() = check {
        answers()
        val socket = OkHttpSocketFactory().connect(url)
        socket.send("(leave-game \"asha\")")
        socket.close()
        assertFalse(socket.isOpen)
        assertEquals("(leave-game \"asha\")", heard.receive())
        assertEquals("closed", heard.receive())
    }

    @Test
    fun `a connection given up just as it opened is closed`() = check {
        answers()
        val waiting = LinkedBlockingQueue<Runnable>()
        val thread = object : CoroutineDispatcher() {
            override fun dispatch(context: CoroutineContext, block: Runnable) = waiting.put(block)
        }
        val connecting = CoroutineScope(thread).launch { OkHttpSocketFactory().connect(url) }
        waiting.take().run()
        val opened = waiting.take() // it is open, and the session's thread hasn't got round to it yet
        connecting.cancel()
        opened.run()
        assertEquals("cut", withTimeout(5_000) { heard.receive() })
    }

    @Test
    fun `the end is noticed when the server closes`() = check {
        answers()
        val socket = OkHttpSocketFactory().connect(url)
        sockets.receive().close(1000, null)
        assertTrue(socket.incoming.receiveCatching().isClosed)
        assertFalse(socket.isOpen)
    }

    @Test
    fun `the end is noticed when the connection breaks`() = check {
        answers()
        val socket = OkHttpSocketFactory().connect(url)
        sockets.receive()
        server.shutdown()
        assertTrue(socket.incoming.receiveCatching().isClosed)
        assertFalse(socket.isOpen)
        socket.send("(ping)") // goes nowhere, and does no harm
    }

    @Test
    fun `a server that refuses is an error`() = check {
        server.enqueue(MockResponse().setResponseCode(503))
        assertFailsWith<SocketError> { OkHttpSocketFactory().connect(url) }
    }

    @Test
    fun `a server that never answers is given up`() = check {
        server.enqueue(MockResponse().setSocketPolicy(SocketPolicy.NO_RESPONSE))
        val error = assertFailsWith<SocketError> { OkHttpSocketFactory().connect(url) }
        assertEquals("no answer to the handshake in 12000 ms", error.message)
    }
}
