package dev.synth.core

private val PLAYER_ID = Regex("""[^\s"'()<>,;|]*@game\.local""", RegexOption.IGNORE_CASE)
// A name is at most 20 characters, and nothing in plain text says where it starts, so a little more can go with it.
private val TABLE_NAME = Regex("""[^"“\n]{0,20}'s table #[a-z0-9]+""", RegexOption.IGNORE_CASE)

/**
 * Text that may leave the phone in a crash report, without the player IDs, table names (they hold the host's name)
 * and [secrets] in it: this player's own name, ID and key.
 */
fun scrubPlayers(text: String, secrets: List<String?> = emptyList()): String {
    var clean = text.replace(PLAYER_ID, "[player]").replace(TABLE_NAME, "[table]")
    for (secret in secrets) {
        if (secret.isNullOrBlank()) continue
        // Whole words only: a player called "a" shouldn't blank out every a.
        clean = clean.replace(Regex("(?<![\\p{L}\\p{N}])${Regex.escape(secret)}(?![\\p{L}\\p{N}])", RegexOption.IGNORE_CASE), "[player]")
    }
    return clean
}
