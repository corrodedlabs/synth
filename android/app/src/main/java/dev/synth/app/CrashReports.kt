package dev.synth.app

import android.content.Context
import dev.synth.core.scrubPlayers
import io.sentry.Breadcrumb
import io.sentry.Sentry
import io.sentry.SentryBaseEvent
import io.sentry.SentryEvent
import io.sentry.SentryOptions
import io.sentry.android.core.SentryAndroid
import java.io.File
import java.util.concurrent.Executors

/**
 * Crashes, freezes and errors go to Sentry, only while the player has Diagnostics on and never from a debug
 * build. The manifest turns off Sentry's own start, so nothing runs before start() here.
 *
 * Sentry marks every report with an ID it keeps in the app's files. We delete that file at each launch, so an
 * ID lasts one run of the app at most, and strip it from errors and traces too. Player IDs and names are cut
 * out of any text (scrubPlayers).
 */
object CrashReports {
    // Stopping can wait on Sentry's own threads, so the switch works off the main thread, in order.
    private val worker = Executors.newSingleThreadExecutor()

    /** What the players met lately go by, to be taken out of whatever is sent. */
    @Volatile
    var names: List<String> = emptyList()

    /** At launch, so a crash while starting is caught too. */
    fun launch(context: Context) = if (PrefsStore(context).diagnostics) start(context) else clear(context)

    /** The Diagnostics switch moved. */
    fun follow(context: Context, on: Boolean) = worker.execute {
        if (on) {
            start(context)
        } else {
            if (Sentry.isEnabled()) Sentry.close()
            clear(context)
        }
    }

    private fun start(context: Context) {
        if (BuildConfig.DEBUG || Sentry.isEnabled()) return
        File(context.filesDir, "INSTALLATION").delete()
        val store = PrefsStore(context)
        val scrub = { text: String -> scrubPlayers(text, listOf(store.playerName, store.playerId, store.playerKey) + names) }
        SentryAndroid.init(context) { options ->
            options.beforeSend = SentryOptions.BeforeSendCallback { event, _ -> event.also { strip(it, scrub) } }
            options.beforeSendTransaction = SentryOptions.BeforeSendTransactionCallback { trace, _ -> trace.also { strip(it, scrub) } }
            options.beforeBreadcrumb = SentryOptions.BeforeBreadcrumbCallback { crumb, _ -> crumb.also { strip(it, scrub) } }
        }
    }

    private fun strip(event: SentryBaseEvent, scrub: (String) -> String) {
        event.user = null
        event.contexts.device?.id = null
        event.breadcrumbs?.forEach { strip(it, scrub) }
        if (event !is SentryEvent) return
        event.message?.run {
            message = message?.let(scrub)
            formatted = formatted?.let(scrub)
            params = params?.map(scrub)
        }
        event.exceptions?.forEach { error -> error.value = error.value?.let(scrub) }
    }

    private fun strip(crumb: Breadcrumb, scrub: (String) -> String) {
        crumb.message = crumb.message?.let(scrub)
        for ((key, value) in crumb.data.toMap()) if (value is String) crumb.setData(key, scrub(value))
    }

    /** What was waiting to go, and the ID, when the player has said no. */
    private fun clear(context: Context) {
        File(context.cacheDir, "sentry").deleteRecursively()
        File(context.filesDir, "INSTALLATION").delete()
    }
}
