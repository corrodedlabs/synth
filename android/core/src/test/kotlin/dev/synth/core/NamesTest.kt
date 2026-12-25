package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals

class NamesTest {
    private val family = "👨‍👩‍👧‍👦"

    @Test
    fun `characters are counted as people see them`() {
        assertEquals(listOf("A", "s", "h", "a"), characters("Asha"))
        assertEquals(listOf("മീ", "ര"), characters("മീര"))
        assertEquals(listOf("ക്ഷേ", "മ"), characters("ക്ഷേമ"))
        assertEquals(listOf("न्‍यू"), characters("न्‍यू"))
        assertEquals(listOf(family, "é", "👩🏽‍🚀", "🇮🇳"), characters("${family}é👩🏽‍🚀🇮🇳"))
        assertEquals(emptyList(), characters(""))
    }

    @Test
    fun `a name is cut at 20 of them, never inside one`() {
        assertEquals("a".repeat(20), firstCharacters("a".repeat(30), NAME_LIMIT))
        assertEquals("ക്ഷ".repeat(20), firstCharacters("ക്ഷ".repeat(30), NAME_LIMIT))
        assertEquals(family.repeat(20), firstCharacters(family.repeat(30), NAME_LIMIT))
        assertEquals("അനിൽ കുമാർ", firstCharacters("അനിൽ കുമാർ", NAME_LIMIT))
    }

    @Test
    fun `the initial is a whole character`() {
        assertEquals("A", initial(" asha"))
        assertEquals("മീ", initial("മീര"))
        assertEquals(family, initial("$family Rao"))
        assertEquals("", initial(" "))
    }

    @Test
    fun `a table's number is kept apart from its player's name`() {
        assertEquals("Bartholomew Longname" to "'s table #k7x", tableNameParts("Bartholomew Longname's table #k7x"))
        assertEquals("മീര" to "'s table #k7x", tableNameParts("മീര's table #k7x"))
        assertEquals("A's table #1" to "'s table #k7x", tableNameParts("A's table #1's table #k7x"))
        assertEquals("lobby" to "", tableNameParts("lobby"))
    }

    @Test
    fun `players go by the names the server gave, and by their email's letters without one`() {
        val members = listOf("player-a1b2c3@game.local", "asha-d4e5f6@game.local", "bot-1", "jos-g7h8i9@game.local")
        val names = mapOf("player-a1b2c3@game.local" to "മീര", "asha-d4e5f6@game.local" to "", "jos-g7h8i9@game.local" to "Mira")
        val profiles = playerProfiles(members, names)
        assertEquals("മീര", profiles.getValue(members[0]).displayName)
        assertEquals("മീ", profiles.getValue(members[0]).avatar)
        assertEquals("Player", profiles.getValue(members[1]).displayName)
        // bot-1 would be Mira, and a person has that name
        assertEquals("Arjun", profiles.getValue(members[2]).displayName)
        assertEquals("asha", memberDisplayName(members[1], members))
    }
}
