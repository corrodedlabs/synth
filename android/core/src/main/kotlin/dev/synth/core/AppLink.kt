package dev.synth.core

import java.net.URLDecoder

/** What a link that opened the app asks for. */
sealed interface AppLink {
    /** Sit down at this table. */
    data class Invite(val room: String) : AppLink

    /** A page of the website, such as the rules: it belongs in the browser. */
    data class Page(val url: String) : AppLink
}

// The game's website, and its old name, for links shared before 0.2.
private val WEB_HOSTS = setOf("28.corrodedlabs.com", "respawnfi.com")

private val LINK = Regex("""^([A-Za-z][A-Za-z0-9+.-]*)://([^/?#]*)([^?#]*)(?:\?([^#]*))?(?:#.*)?$""")

/**
 * Reads a link: synth28://join/ROOM, or ?join=ROOM on the website. Null for the website's front page, which is
 * the game itself, and for anything else. Any app can send any text here, so nothing in it may throw.
 */
fun readAppLink(link: String?): AppLink? {
    val (scheme, authority, path, query) = LINK.find(link ?: return null)?.destructured ?: return null
    val host = authority.lowercase()
    return when (scheme.lowercase()) {
        "synth28" -> path.takeIf { host == "join" }?.trimEnd('/')?.substringAfterLast('/')
            // A plus is a plus in a path, and a space only in a query.
            ?.let { decode(it.replace("+", "%2B")) }?.let(::invite)
        "https", "http" -> {
            if (host !in WEB_HOSTS) return null
            query.split('&').firstOrNull { it.startsWith("join=") }?.let { invite(decode(it.removePrefix("join="))) }
                ?: AppLink.Page(link).takeIf { path.trim('/').isNotEmpty() }
        }
        else -> null
    }
}

private fun invite(room: String): AppLink? = room.takeIf { it.isNotBlank() }?.let(AppLink::Invite)

private fun decode(text: String): String = try {
    URLDecoder.decode(text, "UTF-8")
} catch (_: IllegalArgumentException) {
    text  // a stray % that isn't an escape
}
