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

/** The server names these channels in what it sends (push.rkt). Each has a switch of its own in Android's settings. */
const val INVITE_CHANNEL = "invites"
const val REMINDER_CHANNEL = "reminders"

enum class InviteNotices { UNAVAILABLE, OFF, ON }

/**
 * Notifications of invites, and reminders to play, for when the app isn't open. Firebase carries them, and only a build made with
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
            val reminders = NotificationChannel(REMINDER_CHANNEL, "Reminders", NotificationManager.IMPORTANCE_DEFAULT)
            reminders.description = "Game nights, and a nudge when you haven't played for a while"
            app.getSystemService(NotificationManager::class.java).createNotificationChannels(listOf(channel, reminders))
        }
    }

    /** What the phone allows: the app's notifications, and this kind of them. */
    private fun allows(channel: String): Boolean {
        val manager = NotificationManagerCompat.from(app)
        return manager.areNotificationsEnabled() &&
            manager.getNotificationChannel(channel)?.importance != NotificationManager.IMPORTANCE_NONE
    }

    val state: InviteNotices
        get() = when {
            !available -> InviteNotices.UNAVAILABLE
            allows(INVITE_CHANNEL) || allows(REMINDER_CHANNEL) -> InviteNotices.ON
            else -> InviteNotices.OFF
        }

    /** Tells the server where to send them, or not to any more. [send] gives false when there is no connection: the
     * next one asks again. */
    fun sync(send: (PlayerCommand) -> Boolean) {
        if (state == InviteNotices.ON) {
            FirebaseMessaging.getInstance().token.addOnSuccessListener { token ->
                if (state != InviteNotices.ON) return@addOnSuccessListener
                store.pushToken = token
                val offset = TimeZone.getDefault().getOffset(System.currentTimeMillis()) / 60_000
                send(PlayerCommand.PushToken(token, offset, allows(INVITE_CHANNEL), allows(REMINDER_CHANNEL)))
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
