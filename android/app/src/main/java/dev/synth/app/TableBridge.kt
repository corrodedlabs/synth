package dev.synth.app

import android.os.Handler
import android.os.Looper
import android.util.Log

/** The line to the native table. Commands go down as text (native/src/table.h lists them). */
object TableBridge {
    private val main = Handler(Looper.getMainLooper())

    @Volatile
    var onPlay: ((String) -> Unit)? = null

    @Volatile
    var onUnplayable: ((String) -> Unit)? = null

    @Volatile
    var onRaise: ((String) -> Unit)? = null

    private var loaded = false

    /**
     * The app is off screen, where the native table stands still: commands would pile up, play out in a rush on
     * the way back, and overflow its queue. They're dropped, and GameController.tableBack sends the table afresh.
     */
    var away = false

    /** The activity loads the native libraries before this is called. */
    fun attach() {
        nativeAttach()
        loaded = true
    }

    /**
     * Null when this phone's GPU can run the table, else why not. It runs before SDL starts, so it
     * loads the native libraries itself; SDL loading them again later does nothing.
     */
    fun gpuProblem(): String? {
        try {
            System.loadLibrary("SDL3")
            System.loadLibrary("main")
        } catch (e: UnsatisfiedLinkError) {
            Log.w("synth", "native libraries didn't load for the GPU check: ${e.message}")
            return null  // SDL then reports the broken install itself.
        }
        return nativeGpuSupported(BuildConfig.DEBUG)
    }

    fun command(line: String) {
        if (loaded && !away) nativeCommand(line)
    }

    /**
     * Where the table puts each seat for a view [width] by [height] dp (table_fitted_layout in native/src/table.c):
     * x and y of seats 1, 2 and 3, then of our card, and the highest a raised card of the hand reaches. The overlay
     * draws the rings there, so they line up with the cards. [top] and [side] are what the camera's cutout takes, which
     * the table has to be told as well (the `cutout` command).
     * The activity loads the native libraries before any table is shown.
     */
    fun layout(width: Float, height: Float, top: Float, side: Float): FloatArray = nativeLayout(width, height, top, side)

    /** Left, top, right and bottom, in dp, of each card in a hand of [count] in such a view (table_fan_bounds). */
    fun fan(width: Float, height: Float, count: Int): FloatArray = nativeFan(width, height, count)

    /** The table's diagnostics snapshot as JSON (native/src/diagnostics.h), "{}" before it starts. */
    fun diagnostics(): String = if (loaded) nativeDiagnostics() else "{}"

    /** From the native game thread: hop to the thread the session lives on. */
    @JvmStatic
    fun onCardPlayed(card: String) {
        main.post { onPlay?.invoke(card) }
    }

    @JvmStatic
    fun onCardUnplayable(card: String) {
        main.post { onUnplayable?.invoke(card) }
    }

    @JvmStatic
    fun onCardRaised(card: String) {
        main.post { onRaise?.invoke(card) }
    }

    @JvmStatic
    private external fun nativeAttach()

    @JvmStatic
    private external fun nativeCommand(line: String)

    @JvmStatic
    private external fun nativeDiagnostics(): String

    @JvmStatic
    private external fun nativeLayout(width: Float, height: Float, top: Float, side: Float): FloatArray

    @JvmStatic
    private external fun nativeFan(width: Float, height: Float, count: Int): FloatArray

    /** Null when supported, else the reason. [debug] lets debug.synth.force_unsupported force a failure. */
    @JvmStatic
    private external fun nativeGpuSupported(debug: Boolean): String?
}
