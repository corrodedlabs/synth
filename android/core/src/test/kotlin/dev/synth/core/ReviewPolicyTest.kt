package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertFalse
import kotlin.test.assertTrue

class ReviewPolicyTest {
    private val dayMs = 24L * 60L * 60L * 1000L

    @Test
    fun `prompts after at least one win or two completed matches`() {
        assertFalse(shouldAskForReview(matchesCompleted = 0, matchWins = 0, lastPromptMs = 0L, nowMs = 100 * dayMs))
        assertFalse(shouldAskForReview(matchesCompleted = 1, matchWins = 0, lastPromptMs = 0L, nowMs = 100 * dayMs))
        assertTrue(shouldAskForReview(matchesCompleted = 1, matchWins = 1, lastPromptMs = 0L, nowMs = 100 * dayMs))
        assertTrue(shouldAskForReview(matchesCompleted = 2, matchWins = 0, lastPromptMs = 0L, nowMs = 100 * dayMs))
    }

    @Test
    fun `respects the 15-day cooldown after prompting`() {
        val promptedAt = 100 * dayMs
        assertFalse(shouldAskForReview(matchesCompleted = 3, matchWins = 2, lastPromptMs = promptedAt, nowMs = promptedAt + 14 * dayMs))
        assertFalse(shouldAskForReview(matchesCompleted = 10, matchWins = 5, lastPromptMs = promptedAt, nowMs = promptedAt + REVIEW_COOLDOWN_MS - 1L))
        assertTrue(shouldAskForReview(matchesCompleted = 3, matchWins = 1, lastPromptMs = promptedAt, nowMs = promptedAt + REVIEW_COOLDOWN_MS))
        assertTrue(shouldAskForReview(matchesCompleted = 4, matchWins = 0, lastPromptMs = promptedAt, nowMs = promptedAt + 20 * dayMs))
    }

    @Test
    fun `does not prompt if wall clock moved backward`() {
        val promptedAt = 100 * dayMs
        assertFalse(shouldAskForReview(matchesCompleted = 5, matchWins = 3, lastPromptMs = promptedAt, nowMs = promptedAt - 1_000L))
    }
}
