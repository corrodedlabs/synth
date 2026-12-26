package dev.synth.app

import android.content.ContentResolver
import android.content.Context
import android.content.ContextWrapper
import android.content.SharedPreferences
import dev.synth.core.GameAction
import dev.synth.core.GamePhase
import kotlin.test.Test
import kotlin.test.assertFalse
import kotlin.test.assertNull
import kotlin.test.assertTrue

/** What the screens read, with no connection and no native table behind it. */
class GameControllerTest {
    private val phone = object : ContextWrapper(null) {
        val prefs = MemoryPreferences()
        override fun getApplicationContext(): Context = this
        override fun getContentResolver(): ContentResolver = object : ContentResolver(null) {}
        override fun getSharedPreferences(name: String?, mode: Int): SharedPreferences = prefs
    }

    private fun controller() = GameController(phone).also {
        // Android's own classes answer 0 here, which reads as animations turned off: there would be no shuffle.
        GameController::class.java.getDeclaredMethod("setReduceMotion", Boolean::class.java).apply { isAccessible = true }.invoke(it, false)
    }

    private fun stopsMidShuffle(end: GameAction) {
        val controller = controller()
        controller.dispatch(GameAction.RoomEntered("t", listOf("asha-1@game.local"), isHost = true, target = 2))
        controller.presentDeal(1, firstPacket = true)
        controller.showPlayHint("Wait for your turn")
        assertTrue(controller.shuffling)

        controller.dispatch(end)
        assertFalse(controller.shuffling)
        assertNull(controller.playHint)
        // the native table has no deck left to deal the second packets from
        assertTrue(controller.presentDeal(1, firstPacket = false) == 0L)
    }

    @Test
    fun `leaving the table in the middle of the shuffle clears it`() = stopsMidShuffle(GameAction.RoomLeft)

    // As when another device takes over. The next lobby would show the table instead of its seats.
    @Test
    fun `the connection's end in the middle of the shuffle clears it too`() = stopsMidShuffle(GameAction.PhaseChanged(GamePhase.IDLE))
}
