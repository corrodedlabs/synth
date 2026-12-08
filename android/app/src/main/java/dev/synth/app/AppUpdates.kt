package dev.synth.app

import android.app.Activity
import android.util.Log
import com.google.android.play.core.appupdate.AppUpdateInfo
import com.google.android.play.core.appupdate.AppUpdateManagerFactory
import com.google.android.play.core.appupdate.AppUpdateOptions
import com.google.android.play.core.install.InstallStateUpdatedListener
import com.google.android.play.core.install.model.AppUpdateType
import com.google.android.play.core.install.model.InstallStatus
import com.google.android.play.core.install.model.UpdateAvailability

/** What the start screen offers about a newer version on the Play Store. */
enum class UpdateOffer { NONE, AVAILABLE, DOWNLOADING, READY }

/**
 * Asks the Play Store whether there's a newer version, and if so lets the start screen offer it. Play's flexible
 * update: the player says yes in Play's own sheet, it downloads while they play, and once it's down the start
 * screen offers a restart that installs it. Nothing is ever forced: the server's update-required is for that.
 * A copy not installed from Play (a debug build, a sideloaded APK) hears nothing back, and offers nothing.
 */
class AppUpdates(private val activity: Activity, private val controller: GameController) {
    private val manager = AppUpdateManagerFactory.create(activity)
    private var info: AppUpdateInfo? = null

    private val listener = InstallStateUpdatedListener { state ->
        controller.updateOffer = when (state.installStatus()) {
            InstallStatus.PENDING, InstallStatus.DOWNLOADING -> UpdateOffer.DOWNLOADING
            InstallStatus.DOWNLOADED -> UpdateOffer.READY
            InstallStatus.FAILED, InstallStatus.CANCELED -> UpdateOffer.AVAILABLE
            else -> controller.updateOffer
        }
    }

    fun start() {
        manager.registerListener(listener)
        controller.startUpdate = ::download
        controller.finishUpdate = { manager.completeUpdate() }
    }

    fun stop() {
        manager.unregisterListener(listener)
        controller.startUpdate = null
        controller.finishUpdate = null
    }

    /** On each return to the app: a download finished while it was away is ready to install. */
    fun check() {
        manager.appUpdateInfo
            .addOnSuccessListener { found ->
                info = found
                controller.updateOffer = when {
                    found.installStatus() == InstallStatus.DOWNLOADED -> UpdateOffer.READY
                    found.installStatus() == InstallStatus.DOWNLOADING -> UpdateOffer.DOWNLOADING
                    found.updateAvailability() == UpdateAvailability.UPDATE_AVAILABLE &&
                        found.isUpdateTypeAllowed(AppUpdateType.FLEXIBLE) -> UpdateOffer.AVAILABLE
                    else -> UpdateOffer.NONE
                }
            }
            .addOnFailureListener { Log.i("synth", "no update check: ${it.message}") }
    }

    private fun download() {
        val found = info ?: return
        try {
            manager.startUpdateFlowForResult(found, activity, AppUpdateOptions.defaultOptions(AppUpdateType.FLEXIBLE), REQUEST)
        } catch (e: Exception) {
            // The info goes stale once used; the next check fetches a fresh one.
            Log.i("synth", "update flow didn't start: ${e.message}")
            check()
        }
    }

    companion object {
        const val REQUEST = 2807
    }
}
