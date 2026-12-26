package dev.synth.app.ui

import androidx.compose.runtime.Composable
import androidx.compose.runtime.DisposableEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.rememberUpdatedState
import androidx.compose.runtime.staticCompositionLocalOf

/**
 * What Back closes, the last opened first. SDLActivity is a plain Activity, without the dispatcher that
 * Compose's BackHandler needs, so the activity asks here on every Back (GameActivity.onBack).
 */
class BackLayers {
    private val layers = mutableListOf<() -> Unit>()

    /** Closes the top screen or panel. False when only the table or the start screen is left. */
    fun closeTop(): Boolean {
        val close = layers.lastOrNull() ?: return false
        close()
        return true
    }

    internal fun add(close: () -> Unit) = layers.add(close)
    internal fun remove(close: () -> Unit) = layers.remove(close)
}

internal val LocalBackLayers = staticCompositionLocalOf { BackLayers() }

/** While this is on screen, Back calls [close] instead of leaving the app. */
@Composable
internal fun ClosesOnBack(close: () -> Unit) {
    val layers = LocalBackLayers.current
    val latest by rememberUpdatedState(close)
    DisposableEffect(layers) {
        val layer = { latest() }
        layers.add(layer)
        onDispose { layers.remove(layer) }
    }
}
