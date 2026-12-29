package dev.synth.app

import android.content.Context
import dev.synth.core.GameSocket
import dev.synth.core.GameSocketFactory
import dev.synth.core.LeftSeat
import dev.synth.core.SessionStore
import dev.synth.core.SocketError
import dev.synth.core.StoredLobby
import java.util.concurrent.TimeUnit
import kotlin.coroutines.resume
import kotlin.coroutines.resumeWithException
import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.channels.ReceiveChannel
import kotlinx.coroutines.suspendCancellableCoroutine
import kotlinx.coroutines.withTimeoutOrNull
import okhttp3.OkHttpClient
import okhttp3.Request
import okhttp3.Response
import okhttp3.WebSocket
import okhttp3.WebSocketListener

/** The saved identity, the same things the web client keeps in localStorage. */
class PrefsStore(context: Context) : SessionStore {
    private val prefs = context.getSharedPreferences("synth", Context.MODE_PRIVATE)

    override var playerId: String?
        get() = prefs.getString("player-id", null)
        set(value) = prefs.edit().putString("player-id", value).apply()
    override var playerKey: String?
        get() = prefs.getString("player-key", null)
        set(value) = prefs.edit().putString("player-key", value).apply()
    override var tableTag: String?
        get() = prefs.getString("table-tag", null)
        set(value) = prefs.edit().putString("table-tag", value).apply()
    override var playerName: String?
        get() = prefs.getString("player-name", null)
        set(value) = prefs.edit().putString("player-name", value).apply()
    override var activeMatch: String?
        get() = prefs.getString("active-match", null)
        set(value) = prefs.edit().putString("active-match", value).apply()
    override var lobby: StoredLobby?
        get() {
            val email = prefs.getString("lobby-player", null) ?: return null
            val room = prefs.getString("lobby-room", null) ?: return null
            return StoredLobby(email, room, prefs.getLong("lobby-at", 0L))
        }
        set(value) = prefs.edit()
            .putString("lobby-player", value?.email)
            .putString("lobby-room", value?.room)
            .putLong("lobby-at", value?.at ?: 0L)
            .apply()
    override var left: LeftSeat?
        get() {
            val email = prefs.getString("left-player", null) ?: return null
            return LeftSeat(email, prefs.getString("left-room", null), prefs.getLong("left-at", 0L), prefs.getBoolean("left-told", false))
        }
        set(value) = prefs.edit()
            .putString("left-player", value?.email)
            .putString("left-room", value?.room)
            .putLong("left-at", value?.at ?: 0L)
            .putBoolean("left-told", value?.told ?: false)
            .apply()

    var reduceMotion: Boolean
        get() = prefs.getBoolean("reduce_motion", false)
        set(value) = prefs.edit().putBoolean("reduce_motion", value).apply()

    var muted: Boolean
        get() = prefs.getBoolean("muted", false)
        set(value) = prefs.edit().putBoolean("muted", value).apply()

    /** Send diagnostics reports (Diagnostics.kt). On unless the player turns it off in the menu. */
    var diagnostics: Boolean
        get() = prefs.getBoolean("diagnostics", true)
        set(value) = prefs.edit().putBoolean("diagnostics", value).apply()

    /** The player has seen that others can see them. */
    var playersTold: Boolean
        get() = prefs.getBoolean("players-told", false)
        set(value) = prefs.edit().putBoolean("players-told", value).apply()

    /** Wants a notification when somebody invites them. The phone has its own say (InvitePush). */
    var inviteNotices: Boolean
        get() = prefs.getBoolean("invite-notices", true)
        set(value) = prefs.edit().putBoolean("invite-notices", value).apply()

    /** Android's own question about notifications has been put. */
    var noticesAsked: Boolean
        get() = prefs.getBoolean("notices-asked", false)
        set(value) = prefs.edit().putBoolean("notices-asked", value).apply()

    /** Where the server sends notifications, as we last told it. */
    var pushToken: String?
        get() = prefs.getString("push-token", null)
        set(value) = prefs.edit().putString("push-token", value).apply()

    /** Completed matches (win or loss) on this device, used by AppReviews. */
    var matchesCompleted: Int
        get() = prefs.getInt("matches_completed", 0)
        set(value) = prefs.edit().putInt("matches_completed", value).apply()

    /** Completed match wins on this device, used by AppReviews. */
    var matchWins: Int
        get() = prefs.getInt("match_wins", 0)
        set(value) = prefs.edit().putInt("match_wins", value).apply()

    /** Epoch ms when the in-app review sheet was last requested, for the 15-day cooldown. */
    var lastReviewPromptMs: Long
        get() = prefs.getLong("last_review_prompt_ms", 0L)
        set(value) = prefs.edit().putLong("last_review_prompt_ms", value).apply()
}

private const val HANDSHAKE_MS = 12_000L

class OkHttpSocketFactory : GameSocketFactory {
    // The ping interval is what notices a dead connection. A phone's network can drop one without a word (a
    // switch between Wi-Fi and mobile data, a moment without signal), and without a ping the app waits for
    // Android to give up on it, which can take a minute or more with the table frozen. OkHttp pings this often
    // and fails the socket when no pong is back by the next ping (the server's WebSocket library answers
    // pings itself), so the session's reconnect starts within about 20 seconds.
    private val client = OkHttpClient.Builder()
        .connectTimeout(8, TimeUnit.SECONDS)
        .readTimeout(0, TimeUnit.SECONDS)
        .pingInterval(10, TimeUnit.SECONDS)
        .build()

    // OkHttp's connect timeout stops at TCP: a server that accepts and then says nothing would hang here.
    override suspend fun connect(url: String): GameSocket =
        withTimeoutOrNull(HANDSHAKE_MS) { open(url) } ?: throw SocketError("no answer to the handshake in $HANDSHAKE_MS ms")

    private suspend fun open(url: String): GameSocket = suspendCancellableCoroutine { continuation ->
        val incoming = Channel<String>(Channel.UNLIMITED)
        val socket = OkHttpGameSocket(incoming)
        val request = Request.Builder().url(url).build()
        val web = client.newWebSocket(request, object : WebSocketListener() {
            override fun onOpen(webSocket: WebSocket, response: Response) {
                socket.open = true
                if (continuation.isActive) continuation.resume(socket)
            }

            override fun onMessage(webSocket: WebSocket, text: String) {
                incoming.trySend(text)
            }

            override fun onClosing(webSocket: WebSocket, code: Int, reason: String) {
                webSocket.close(1000, null)
            }

            override fun onClosed(webSocket: WebSocket, code: Int, reason: String) {
                socket.open = false
                incoming.close()
            }

            override fun onFailure(webSocket: WebSocket, t: Throwable, response: Response?) {
                socket.open = false
                incoming.close(t)
                if (continuation.isActive) {
                    continuation.resumeWithException(SocketError(t.toString()))
                }
            }
        })
        socket.web = web
        continuation.invokeOnCancellation { web.cancel() }
    }
}

private class OkHttpGameSocket(private val channel: Channel<String>) : GameSocket {
    @Volatile
    var open = false
    lateinit var web: WebSocket

    override val incoming: ReceiveChannel<String> get() = channel
    override val isOpen: Boolean get() = open

    override fun send(text: String) {
        if (open) web.send(text)
    }

    // OkHttp sends what's queued before the close frame.
    override fun close() {
        open = false
        web.close(1000, null)
    }

    override fun drop() {
        open = false
        web.cancel()
        channel.close()
    }
}
