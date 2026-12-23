package dev.synth.app

import android.content.ActivityNotFoundException
import android.content.Context
import android.content.Intent
import android.net.Uri
import android.util.Log
import androidx.browser.customtabs.CustomTabsClient
import androidx.browser.customtabs.CustomTabsIntent

/** The web game: the same tables, for phones and browsers the app can't serve. */
const val WEB_URL = "https://28.corrodedlabs.com"
const val RULES_URL = "$WEB_URL/rules/"

/**
 * The web game's link to a table, as invites share it. A second table of the same name ends in "(2)", and a chat
 * app may leave a link's last bracket out of it, so brackets are encoded too.
 */
fun webGameLink(room: String): String =
    "$WEB_URL/?join=" + Uri.encode(room).replace("(", "%28").replace(")", "%29")

/**
 * Opens the web game in a Custom Tab, at [room] when an invite asked for one. The tab goes to a browser
 * by name: the web game's links open this app, so a link sent to no one in particular could come straight
 * back here.
 */
fun openWebGame(context: Context, room: String?) {
    openWebUrl(context, if (room != null) webGameLink(room) else WEB_URL)
}

/** Opens the full illustrated rules page in a Custom Tab. */
fun openFullRules(context: Context) {
    openWebUrl(context, RULES_URL)
}

/** Opens a website page in a browser Custom Tab, bypassing this app's App Links handler. */
fun openWebUrl(context: Context, rawUrl: String) {
    val url = Uri.parse(rawUrl)
    val browser = browserPackage(context)
    if (browser == null) {
        Log.w("synth", "no browser to open ${url.host}${url.path}")  // an invite holds its host's name
        return
    }
    Log.i("synth", "opening ${url.host}${url.path} in $browser")
    val tab = CustomTabsIntent.Builder().setShowTitle(true).build()
    tab.intent.setPackage(browser)
    try {
        tab.launchUrl(context, url)
    } catch (_: ActivityNotFoundException) {
        // A browser without Custom Tabs still opens the page.
        context.startActivity(Intent(Intent.ACTION_VIEW, url).setPackage(browser))
    }
}

/** The browser to use: one with Custom Tabs, the default first, else any that opens web pages. */
private fun browserPackage(context: Context): String? {
    CustomTabsClient.getPackageName(context, null)?.let { return it }
    // Any site but the web game's, so this app isn't among the answers.
    val probe = Intent(Intent.ACTION_VIEW, Uri.parse("https://example.com")).addCategory(Intent.CATEGORY_BROWSABLE)
    return context.packageManager.queryIntentActivities(probe, 0)
        .map { it.activityInfo.packageName }
        .firstOrNull { it != context.packageName }
}
