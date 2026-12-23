package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNull

class AppLinkTest {
    @Test
    fun `an invite names its table`() {
        val room = AppLink.Invite("Asha's table #a1b")
        assertEquals(room, readAppLink("https://28.corrodedlabs.com/?join=Asha's%20table%20%23a1b"))
        assertEquals(room, readAppLink("https://28.corrodedlabs.com/?utm=x&join=Asha%27s+table+%23a1b#top"))
        assertEquals(room, readAppLink("https://respawnfi.com/?join=Asha's%20table%20%23a1b"))
        assertEquals(room, readAppLink("synth28://join/Asha's%20table%20%23a1b"))
        assertEquals(AppLink.Invite("a+b"), readAppLink("synth28://join/a+b"))
        assertEquals(AppLink.Invite("100%"), readAppLink("https://28.corrodedlabs.com/?join=100%"))
    }

    @Test
    fun `a website page is not a table`() {
        for (page in listOf("privacy/", "rules", "ml/rules/", "privacy/?join=")) {
            val url = "https://28.corrodedlabs.com/$page"
            assertEquals(AppLink.Page(url), readAppLink(url))
        }
        assertEquals(AppLink.Page("https://respawnfi.com/privacy/#contact"), readAppLink("https://respawnfi.com/privacy/#contact"))
    }

    @Test
    fun `the front page is the game itself`() {
        assertNull(readAppLink("https://28.corrodedlabs.com"))
        assertNull(readAppLink("https://28.corrodedlabs.com/?utm_source=x#handover=y"))
    }

    @Test
    fun `odd links ask for nothing`() {
        val odd = listOf(
            null, "", "mailto:x", "mailto:x?join=y", "tel:123", "synth28:join", "synth28://join", "synth28://join/",
            "synth28://other/room", "https://example.com/privacy", "https://example.com/?join=x", "file:///etc/hosts",
            "content://x/y", "https://", "://", "\u0000",
        )
        for (link in odd) assertNull(readAppLink(link), "$link")
    }

    @Test
    fun `an invite may hold any script`() {
        assertEquals(
            AppLink.Invite("മീര's table #a1b (2)"),
            readAppLink("https://28.corrodedlabs.com/?join=%E0%B4%AE%E0%B5%80%E0%B4%B0's%20table%20%23a1b%20%282%29"),
        )
    }
}
