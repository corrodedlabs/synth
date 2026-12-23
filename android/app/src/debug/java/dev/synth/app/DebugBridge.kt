package dev.synth.app

import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent

/**
 * Lets an end-to-end test reach what a finger can't, in debug builds only:
 *   adb shell am broadcast -a dev.synth.app.DEBUG --es cmd state
 * "update-available" and "update-ready" show the start screen's update offer as if Play had one; its
 * buttons then only log (a debug build isn't installed from Play, so Play never offers it one).
 * "fatal" makes the native table fail as a broken graphics driver would, to see how the phone records it.
 * The answers go to logcat under the tag synth.
 */
class DebugBridge : BroadcastReceiver() {
    override fun onReceive(context: Context, intent: Intent) {
        val controller = (context.applicationContext as SynthApp).controller
        when (intent.getStringExtra("cmd")) {
            "state" -> controller.logState()
            "dump" -> TableBridge.command("dump")
            "fatal" -> TableBridge.command("fatal")
            "drop" -> controller.dropSocket()
            "update-available", "update-ready" -> {
                controller.updateOffer =
                    if (intent.getStringExtra("cmd") == "update-ready") UpdateOffer.READY else UpdateOffer.AVAILABLE
                controller.startUpdate = { android.util.Log.i("synth", "update: start") }
                controller.finishUpdate = { android.util.Log.i("synth", "update: restart") }
            }
            "review" -> controller.requestReview?.invoke()
        }
    }
}
