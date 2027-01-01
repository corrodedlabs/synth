package dev.synth.app

import android.app.Application
import android.os.Handler
import android.os.Looper

/** The match outlives the activity: a game shouldn't end because Android rebuilt a screen. */
class SynthApp : Application() {
    private val started = lazy { GameController(this) }
    val controller: GameController by started

    /** Firebase calls on a thread of its own, and may have started the process just for this: the next launch sees to it then. */
    fun pushTokenChanged() {
        if (started.isInitialized()) Handler(Looper.getMainLooper()).post { controller.noticesChanged() }
    }

    override fun onCreate() {
        super.onCreate()
        CrashReports.launch(this)
    }
}
