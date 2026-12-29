package dev.synth.app

import android.app.NotificationChannel
import android.app.NotificationManager
import android.content.Context
import androidx.core.app.NotificationManagerCompat
import com.google.firebase.FirebaseApp
import com.google.firebase.messaging.FirebaseMessaging
import com.google.firebase.messaging.FirebaseMessagingService
import dev.synth.core.PlayerCommand
import java.util.TimeZone

/** The server names this channel in what it sends (push.rkt). */
const val INVITE_CHANNEL = "invites"

enum class InviteNotices { UNAVAILABLE, OFF, ON }

/**
 * Notifications of invites, for when the app isn't open. Firebase carries them, and only a build made with
 * google-services.json has it: without the file everything here says it's unavailable. No token is made before the
 * player has been told that others can see them, nor while notifications are off (the manifest turns off Firebase's
 * own start), and one that isn't wanted any more is deleted.
 */
class InvitePush(private val app: Context, private val store: PrefsStore) {
    private val available = FirebaseApp.getApps(app).isNotEmpty()

    init {
        if (available) {
            val channel = NotificationChannel(INVITE_CHANNEL, "Invites to play", NotificationManager.IMPORTANCE_HIGH)
            channel.description = "When another player wants to play with you"
            app.getSystemService(NotificationManager::class.java).createNotificationChannel(channel)
        }
    }

    /** What the phone allows: the app's notifications, and this kind of them. */
    val allowed: Boolean
        get() {
            val manager = NotificationManagerCompat.from(app)
            return manager.areNotificationsEnabled() &&
                manager.getNotificationChannel(INVITE_CHANNEL)?.importance != NotificationManager.IMPORTANCE_NONE
        }

    val state: InviteNotices
        get() = when {
            !available -> InviteNotices.UNAVAILABLE
            store.inviteNotices && store.playersTold && allowed -> InviteNotices.ON
            else -> InviteNotices.OFF
        }

    /** Tells the server where to send them, or not to any more. [send] gives false when there is no connection: the
     * next one asks again. */
    fun sync(send: (PlayerCommand) -> Boolean) {
        if (state == InviteNotices.ON) {
            FirebaseMessaging.getInstance().token.addOnSuccessListener { token ->
                if (state != InviteNotices.ON) return@addOnSuccessListener
                store.pushToken = token
                send(PlayerCommand.PushToken(token, TimeZone.getDefault().getOffset(System.currentTimeMillis()) / 60_000))
            }
        } else {
            val token = store.pushToken ?: return
            send(PlayerCommand.ForgetPushToken(token))
            store.pushToken = null
            // Firebase then refuses it, and the server drops it, even if we were offline.
            if (available) FirebaseMessaging.getInstance().deleteToken()
        }
    }
}

/** Android shows what arrives while the app is closed. With the app open the invite comes on a card instead. */
class InviteService : FirebaseMessagingService() {
    override fun onNewToken(token: String) = (application as SynthApp).pushTokenChanged()
}
