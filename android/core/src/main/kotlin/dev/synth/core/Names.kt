package dev.synth.core

/** The most characters a name may have, as people count them. The server cuts at the same length (names.rkt). */
const val NAME_LIMIT = 20

/** Shown for a player who has given no name that can be shown. */
const val NO_NAME = "Player"

private val CHARACTER = Regex("\\X")

// The sign that joins the consonants on both sides, in Hindi, Bengali, Gujarati, Odia, Telugu and Malayalam.
private const val VIRAMAS = "\u094D\u09CD\u0ACD\u0B4D\u0C4D\u0D4D"
private const val ZWJ = '\u200D'

/**
 * [text] in characters as people see them: a letter with its marks, a conjunct like ക്ഷ, or a family emoji is one.
 * As names.rkt has it: phones and servers don't all know yet that a conjunct stays together.
 */
fun characters(text: String): List<String> {
    val found = mutableListOf<String>()
    for (match in CHARACTER.findAll(text)) {
        val piece = match.value
        val before = found.lastOrNull()
        val sign = before?.let { if (it.length > 1 && it.last() == ZWJ) it[it.length - 2] else it.last() }
        if (sign != null && sign in VIRAMAS && Character.getType(piece.codePointAt(0)) == Character.OTHER_LETTER.toInt()) {
            found[found.lastIndex] = before + piece
        } else {
            found += piece
        }
    }
    return found
}

fun firstCharacters(text: String, count: Int): String = characters(text).take(count).joinToString("")

/** What stands for a player in their ring. */
fun initial(name: String): String = firstCharacters(name.trim(), 1).uppercase()

/** Whether [name] is one a player gave, rather than nothing or the word shown for it. */
fun isRealName(name: String): Boolean = name.trim().lowercase() !in setOf("", "player", "guest")

/** A table's name as its player's name and the rest, "'s table #k7x". Only the first may be shortened: the number tells tables apart. */
fun tableNameParts(room: String): Pair<String, String> {
    val end = room.lastIndexOf("'s table #").takeIf { it >= 0 } ?: room.length
    return room.take(end) to room.drop(end)
}
