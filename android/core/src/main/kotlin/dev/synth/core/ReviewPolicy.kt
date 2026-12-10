package dev.synth.core

/** Minimum completed matches (win or loss) before asking the player to rate the app on Google Play. */
const val REVIEW_MIN_MATCHES = 2

/** Or at least this many match wins (so a player who wins their first match is eligible right away). */
const val REVIEW_MIN_WINS = 1

/** Minimum gap between in-app review requests (15 days); Play also enforces its own quota. */
const val REVIEW_COOLDOWN_MS = 15L * 24L * 60L * 60L * 1000L

/**
 * Pure policy for deciding when to ask Google Play to show its in-app review sheet.
 * Called when a match finishes: eligible once the player has completed at least [minMatches]
 * matches OR won at least [minWins] match, spaced out by [cooldownMs].
 */
fun shouldAskForReview(
    matchesCompleted: Int,
    matchWins: Int,
    lastPromptMs: Long,
    nowMs: Long,
    minMatches: Int = REVIEW_MIN_MATCHES,
    minWins: Int = REVIEW_MIN_WINS,
    cooldownMs: Long = REVIEW_COOLDOWN_MS,
): Boolean {
    if (matchesCompleted < minMatches && matchWins < minWins) return false
    if (lastPromptMs <= 0L) return true
    if (nowMs < lastPromptMs) return false
    return nowMs - lastPromptMs >= cooldownMs
}
