package dev.synth.app

import android.animation.AnimatorSet
import android.animation.ObjectAnimator
import android.Manifest
import android.annotation.SuppressLint
import android.content.Intent
import android.content.res.Configuration
import android.os.Build
import android.os.Bundle
import android.os.SystemClock
import android.provider.Settings
import android.util.Log
import android.view.KeyEvent
import android.view.View
import android.view.ViewGroup
import android.view.animation.PathInterpolator
import android.widget.FrameLayout
import android.window.OnBackInvokedCallback
import android.window.OnBackInvokedDispatcher
import androidx.compose.runtime.Composable
import androidx.compose.ui.platform.ComposeView
import androidx.compose.ui.platform.ViewCompositionStrategy
import androidx.core.animation.doOnEnd
import androidx.core.splashscreen.SplashScreen.Companion.installSplashScreen
import androidx.core.view.WindowCompat
import androidx.lifecycle.Lifecycle
import androidx.lifecycle.LifecycleOwner
import androidx.lifecycle.LifecycleRegistry
import androidx.lifecycle.setViewTreeLifecycleOwner
import androidx.savedstate.SavedStateRegistry
import androidx.savedstate.SavedStateRegistryController
import androidx.savedstate.SavedStateRegistryOwner
import androidx.savedstate.setViewTreeSavedStateRegistryOwner
import dev.synth.app.ui.BackLayers
import dev.synth.app.ui.GameScreens
import dev.synth.app.ui.UnsupportedScreen
import dev.synth.core.AppLink
import dev.synth.core.readAppLink
import org.json.JSONObject
import org.libsdl.app.SDLActivity

private const val NOTICES_REQUEST = 2828

/**
 * SDL draws the table on its surface; Compose lays menus and panels over it. A touch that no panel
 * takes falls through to the table. SDLActivity is a plain Activity, so the owners Compose expects
 * are provided here.
 */
class GameActivity : SDLActivity(), LifecycleOwner, SavedStateRegistryOwner {
    private val registry = LifecycleRegistry(this)
    private val savedState = SavedStateRegistryController.create(this)
    private val backCallback = if (Build.VERSION.SDK_INT >= 33) {
        OnBackInvokedCallback { onBack() }
    } else null

    override val lifecycle: Lifecycle get() = registry
    override val savedStateRegistry: SavedStateRegistry get() = savedState.savedStateRegistry

    private val backLayers = BackLayers()

    private val controller: GameController get() = (application as SynthApp).controller

    /** Why this phone's GPU can't run the table, or null when it can. */
    private var gpuProblem: String? = null

    private val updates by lazy { AppUpdates(this, controller) }
    private val reviews by lazy { AppReviews(this) }

    /** The table an invite link asked for, for "Play in browser" on a phone that can't run it. */
    private var inviteRoom: String? = null

    private val diagnostics by lazy {
        Diagnostics(this) {
            when {
                gpuProblem == null -> controller.serverUrl
                // The controller never starts on this screen, so a debug build's test server is read here.
                BuildConfig.DEBUG -> intent.getStringExtra("server") ?: BuildConfig.SERVER_URL
                else -> BuildConfig.SERVER_URL
            }
        }
    }

    /** The surface SDL draws the table to, for diagnostics. */
    fun surfaceSize(): Pair<Int, Int>? = SDLActivity.mSurface?.let { Pair(it.width, it.height) }

    private fun settings() = JSONObject()
        .put("reduce_motion", controller.reduceMotion)
        .put("muted", controller.muted)
        .put("card_travel_ms", controller.cardTravelMs)

    override fun getLibraries(): Array<String> = arrayOf("SDL3", "main")

    override fun onCreate(savedInstanceState: Bundle?) {
        val createStartMs = SystemClock.elapsedRealtime()
        val splashScreen = installSplashScreen()
        var splashReady = false
        splashScreen.setKeepOnScreenCondition { !splashReady }
        splashScreen.setOnExitAnimationListener { provider ->
            if (controller.reduceMotion) {
                provider.remove()
                return@setOnExitAnimationListener
            }
            try {
                val root = provider.view
                val icon = runCatching { provider.iconView }.getOrNull()
                root.setLayerType(View.LAYER_TYPE_HARDWARE, null)
                icon?.setLayerType(View.LAYER_TYPE_HARDWARE, null)

                val smoothEase = PathInterpolator(0.4f, 0f, 0.2f, 1f)
                val iconLiftPx = -16f * resources.displayMetrics.density

                // Gentle, composed two-stage dissolve:
                // 1) Mandala icon floats slightly up and fades softly (0..380 ms)
                // 2) Sunlit parchment & wordmark melt smoothly into the paper table (180..740 ms)
                val anims = mutableListOf<android.animation.Animator>()
                if (icon != null) {
                    anims += ObjectAnimator.ofFloat(icon, View.ALPHA, 1f, 0f).apply {
                        duration = 380L
                        interpolator = smoothEase
                    }
                    anims += ObjectAnimator.ofFloat(icon, View.TRANSLATION_Y, 0f, iconLiftPx).apply {
                        duration = 420L
                        interpolator = smoothEase
                    }
                }
                anims += ObjectAnimator.ofFloat(root, View.ALPHA, 1f, 0f).apply {
                    startDelay = if (icon != null) 180L else 0L
                    duration = 560L
                    interpolator = smoothEase
                }
                AnimatorSet().apply {
                    playTogether(anims)
                    doOnEnd {
                        root.setLayerType(View.LAYER_TYPE_NONE, null)
                        icon?.setLayerType(View.LAYER_TYPE_NONE, null)
                        provider.remove()
                    }
                    start()
                }
            } catch (_: Throwable) {
                provider.remove()
            }
        }

        // Lay out edge-to-edge from frame 0 so SDL's fullscreen switch never shifts the splash vertically.
        WindowCompat.setDecorFitsSystemWindows(window, false)

        // Before SDL: a phone that can't run the table must get a screen, not a closed app.
        gpuProblem = TableBridge.gpuProblem()
        savedState.performRestore(savedInstanceState)
        super.onCreate(savedInstanceState)
        if (Build.VERSION.SDK_INT >= 33) {
            backCallback?.let {
                onBackInvokedDispatcher.registerOnBackInvokedCallback(OnBackInvokedDispatcher.PRIORITY_DEFAULT, it)
            }
        }
        registry.handleLifecycleEvent(Lifecycle.Event.ON_CREATE)

        gpuProblem?.let { problem ->
            // Only in logcat: nothing leaves the phone.
            Log.i("synth", "this phone can't run the table: $problem")
            handleLink(intent)
            // This replaces SDL's view before the window first draws. SDL starts its native thread, and
            // with it the GPU, only once its surface exists, so neither ever starts.
            setContentView(composeView { UnsupportedScreen(problem) { openWebGame(this@GameActivity, inviteRoom) } })
            // The status icons have to read against the paper.
            WindowCompat.getInsetsController(window, window.decorView).run {
                isAppearanceLightStatusBars = true
                isAppearanceLightNavigationBars = true
            }
            window.decorView.post { splashReady = true }
            // Once laid out, so the report has the window's size.
            window.decorView.postDelayed({ diagnostics.send("unsupported", reason = problem) }, 2_000)
            return
        }

        // A screen reader can't see into SDL's view, and would stop on it as an empty thing the size of the screen.
        SDLActivity.mSurface?.importantForAccessibility = View.IMPORTANT_FOR_ACCESSIBILITY_NO
        controller.onSay = { words -> window.decorView.announceForAccessibility(words) }
        TableBridge.attach()
        addContentView(
            composeView { GameScreens(controller, backLayers, ::shareInvite) },
            FrameLayout.LayoutParams(ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.MATCH_PARENT),
        )
        val remainingHoldMs = if (savedInstanceState == null && !controller.reduceMotion) {
            (850L - (SystemClock.elapsedRealtime() - createStartMs)).coerceAtLeast(0L)
        } else 0L
        window.decorView.postDelayed({ splashReady = true }, remainingHoldMs)

        if (BuildConfig.DEBUG) intent.getStringExtra("server")?.let(controller::useServer)
        controller.resync()
        controller.askForNotices = ::askForNotices
        controller.shareInvite = ::shareInvite
        handleLink(intent)
        controller.start()
        updates.start()
        // By then the table has drawn and measured its frame rate.
        window.decorView.postDelayed({ diagnostics.send("start", settings = settings()) }, 20_000)
        controller.onHandFinished = { diagnostics.send("hand", settings = settings()) }
        controller.onMatchFinished = reviews::onMatchFinished
        controller.requestReview = reviews::requestNow
    }

    override fun onNewIntent(intent: Intent) {
        super.onNewIntent(intent)
        setIntent(intent)
        handleLink(intent)
    }

    /** Display size, or a fold onto the other screen: the overlay follows by itself, and the table is told. */
    override fun onConfigurationChanged(newConfig: Configuration) {
        super.onConfigurationChanged(newConfig)
        sendDensity()
    }

    private fun sendDensity() = TableBridge.command("density ${resources.configuration.densityDpi / 160f}")

    override fun onStart() {
        // Before SDL wakes the table, so it never draws the old one.
        if (gpuProblem == null && TableBridge.away) {
            controller.tableBack()
            sendDensity()
        }
        super.onStart()
        registry.handleLifecycleEvent(Lifecycle.Event.ON_START)
        if (gpuProblem == null) controller.looking(true)
    }

    override fun onResume() {
        super.onResume()
        registry.handleLifecycleEvent(Lifecycle.Event.ON_RESUME)
        if (gpuProblem == null) {
            controller.foreground()
            updates.check()
        }
    }

    override fun onPause() {
        if (gpuProblem == null) diagnostics.send("background", settings = settings())
        registry.handleLifecycleEvent(Lifecycle.Event.ON_PAUSE)
        super.onPause()
    }

    override fun onStop() {
        if (gpuProblem == null) controller.looking(false)
        registry.handleLifecycleEvent(Lifecycle.Event.ON_STOP)
        super.onStop()
        TableBridge.away = true
    }

    override fun onDestroy() {
        if (Build.VERSION.SDK_INT >= 33) {
            backCallback?.let(onBackInvokedDispatcher::unregisterOnBackInvokedCallback)
        }
        registry.handleLifecycleEvent(Lifecycle.Event.ON_DESTROY)
        if (gpuProblem == null) {
            controller.onHandFinished = null
            controller.onMatchFinished = null
            controller.requestReview = null
            controller.onSay = null
            controller.askForNotices = null
            controller.shareInvite = null
            reviews.stop()
            updates.stop()
        }
        super.onDestroy()
    }

    override fun onSaveInstanceState(outState: Bundle) {
        super.onSaveInstanceState(outState)
        savedState.performSave(outState)
    }

    /**
     * Back closes the top screen or panel. With none open it leaves the app running, like Home: closing the
     * activity would tear down the table. Older Android versions send a key event; Android 13+ uses the
     * callback registered in onCreate.
     */
    private fun onBack() {
        if (!backLayers.closeTop()) moveTaskToBack(true)
    }

    @SuppressLint("GestureBackNavigation") // Only the pre-33 fallback; newer versions use backCallback.
    override fun dispatchKeyEvent(event: KeyEvent): Boolean {
        if (Build.VERSION.SDK_INT >= 33) return super.dispatchKeyEvent(event)
        if (event.keyCode != KeyEvent.KEYCODE_BACK) return super.dispatchKeyEvent(event)
        if (event.action == KeyEvent.ACTION_UP && !event.isCanceled) onBack()
        return true
    }

    /** The link that opened the app: an invite, or a page of the website, which this app claims but can't show. */
    private fun handleLink(intent: Intent?) {
        when (val link = readAppLink(intent?.dataString)) {
            is AppLink.Invite -> if (gpuProblem != null) inviteRoom = link.room else controller.offerJoin(link.room)
            is AppLink.Page -> {
                // Coming back from the recent apps brings the old link along.
                val old = intent!!.flags and Intent.FLAG_ACTIVITY_LAUNCHED_FROM_HISTORY != 0
                if (!old) openWebUrl(this, link.url)
            }
            null -> openedByNotice(intent)
        }
    }

    /** A tapped invite notification brings what push.rkt sent with it. Without a table, the invite's card says the rest. */
    private fun openedByNotice(intent: Intent?) {
        if (intent?.getStringExtra("kind") != "invite") return
        val table = intent.getStringExtra("table")?.takeIf { it.isNotBlank() } ?: return
        // Once only: Android brings the same intent along with a rebuilt screen, or from the recent apps.
        intent.removeExtra("table")
        if (intent.flags and Intent.FLAG_ACTIVITY_LAUNCHED_FROM_HISTORY != 0) return
        if (gpuProblem != null) inviteRoom = table else controller.offerJoin(table)
    }

    /** Android asks once or twice, and from Android 13. After that, and before 13, only its settings can turn them on. */
    private fun askForNotices() {
        val permission = Manifest.permission.POST_NOTIFICATIONS
        if (Build.VERSION.SDK_INT >= 33 && (!controller.noticesAsked || shouldShowRequestPermissionRationale(permission))) {
            controller.noticesAsked = true
            requestPermissions(arrayOf(permission), NOTICES_REQUEST)
        } else {
            startActivity(Intent(Settings.ACTION_APP_NOTIFICATION_SETTINGS).putExtra(Settings.EXTRA_APP_PACKAGE, packageName))
        }
    }

    override fun onRequestPermissionsResult(requestCode: Int, permissions: Array<out String>, grantResults: IntArray) {
        if (requestCode == NOTICES_REQUEST) controller.noticesChanged()
        else super.onRequestPermissionsResult(requestCode, permissions, grantResults)
    }

    private fun composeView(content: @Composable () -> Unit) = ComposeView(this).apply {
        setViewTreeLifecycleOwner(this@GameActivity)
        setViewTreeSavedStateRegistryOwner(this@GameActivity)
        setViewCompositionStrategy(ViewCompositionStrategy.DisposeOnViewTreeLifecycleDestroyed)
        setContent(content)
    }

    private fun shareInvite(room: String) {
        val link = webGameLink(room)
        val send = Intent(Intent.ACTION_SEND).apply {
            type = "text/plain"
            putExtra(Intent.EXTRA_TEXT, "Join my 28 table: $link")
        }
        startActivity(Intent.createChooser(send, "Invite to the table"))
    }
}
