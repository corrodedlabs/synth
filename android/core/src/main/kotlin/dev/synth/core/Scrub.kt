package dev.synth.core

import java.text.Normalizer

private val PLAYER_ID = Regex("""[^\s"'()<>,;|]*@game\.local""", RegexOption.IGNORE_CASE)
// A name is at most 20 characters, as people count them: an emoji or a conjunct can take 16 of a computer's. Nothing
// in plain text says where it starts, so a little more can go with it.
private val TABLE_NAME = Regex("""[^"“\n]{0,320}'s table #[a-z0-9]+""", RegexOption.IGNORE_CASE)
// The messages that hold names, up to the end of the line.
private val NAME_MESSAGE = Regex("""\((set-name|name-set|player-names)\b.*""")
// These are written without spaces, so a name can stand right against other words.
private val SPACELESS = setOf(
    Character.UnicodeScript.HAN, Character.UnicodeScript.HIRAGANA, Character.UnicodeScript.KATAKANA, Character.UnicodeScript.THAI,
    Character.UnicodeScript.LAO, Character.UnicodeScript.KHMER, Character.UnicodeScript.MYANMAR,
)
private const val WORD = "[\\p{L}\\p{M}\\p{N}\u200C\u200D]"

/**
 * Text that may leave the phone in a crash report, without the player IDs, table names (they hold the host's name)
 * and [secrets] in it: this player's own name, ID and key.
 */
fun scrubPlayers(text: String, secrets: List<String?> = emptyList()): String {
    var clean = Normalizer.normalize(text, Normalizer.Form.NFC)
        .replace(NAME_MESSAGE, "($1 …)").replace(PLAYER_ID, "[player]").replace(TABLE_NAME, "[table]")
    // The longest first, or "An" would break up "An Li".
    for (secret in secrets.filterNotNull().map { Normalizer.normalize(it.trim(), Normalizer.Form.NFC) }.sortedByDescending { it.length }) {
        if (secret.isEmpty()) continue
        // Whole words only: a player called "a" shouldn't blank out every a.
        val before = if (spaceless(secret.codePointAt(0))) "" else "(?<!$WORD)"
        val after = if (spaceless(secret.codePointBefore(secret.length))) "" else "(?!$WORD)"
        clean = clean.replace(Regex(before + Regex.escape(secret) + after, RegexOption.IGNORE_CASE), "[player]")
    }
    return clean
}

private fun spaceless(codePoint: Int): Boolean = Character.UnicodeScript.of(codePoint) in SPACELESS
