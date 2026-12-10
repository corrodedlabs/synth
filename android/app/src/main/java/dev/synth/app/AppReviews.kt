package dev.synth.app

import android.app.Activity
import android.os.Handler
import android.os.Looper
import android.util.Log
import com.google.android.play.core.review.ReviewManagerFactory
import dev.synth.core.shouldAskForReview

/**
 * Triggers Google Play's native in-app review sheet after a completed match once the player has
 * either completed at least 2 matches or won at least 1 match, with a 15-day cooldown on top of
 * Play's own quota. Never called mid-hand or on a disconnect, and silently does nothing on
 * debug/sideloaded copies where Play declines to show a sheet.
 */
class AppReviews(private val activity: Activity) {
    private val manager = ReviewManagerFactory.create(activity)
    private val store = PrefsStore(activity)
    private val handler = Handler(Looper.getMainLooper())
    private var pending: Runnable? = null

    /** Called when a match finishes; waits briefly so the match-over banner settles before Play's sheet. */
    fun onMatchFinished(won: Boolean) {
        val completed = store.matchesCompleted + 1
        store.matchesCompleted = completed
        val wins = if (won) store.matchWins + 1 else store.matchWins
        if (won) store.matchWins = wins
        val now = System.currentTimeMillis()
        if (!shouldAskForReview(completed, wins, store.lastReviewPromptMs, now)) return
        schedulePrompt(now)
    }

    /** Debug hook: exercises the Play review request immediately without waiting for eligibility. */
    fun requestNow() {
        schedulePrompt(System.currentTimeMillis(), recordCooldown = false)
    }

    fun stop() {
        pending?.let(handler::removeCallbacks)
        pending = null
    }

    private fun schedulePrompt(nowMs: Long, recordCooldown: Boolean = true) {
        pending?.let(handler::removeCallbacks)
        val task = Runnable {
            pending = null
            if (activity.isFinishing || activity.isDestroyed) return@Runnable
            manager.requestReviewFlow()
                .addOnSuccessListener { info ->
                    if (activity.isFinishing || activity.isDestroyed) return@addOnSuccessListener
                    if (recordCooldown) store.lastReviewPromptMs = nowMs
                    manager.launchReviewFlow(activity, info)
                        .addOnCompleteListener { Log.i("synth", "in-app review flow finished") }
                }
                .addOnFailureListener { Log.i("synth", "no in-app review: ${it.message}") }
        }
        pending = task
        handler.postDelayed(task, SETTLE_DELAY_MS)
    }

    companion object {
        private const val SETTLE_DELAY_MS = 1_500L
    }
}
