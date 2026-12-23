package dev.synth.app.ui

import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

class BackLayersTest {
    @Test
    fun `Back closes one layer at a time, the last opened first`() {
        val layers = BackLayers()
        val closed = mutableListOf<String>()
        lateinit var rules: () -> Unit
        lateinit var menu: () -> Unit
        menu = { closed += "menu"; layers.remove(menu) }
        rules = { closed += "rules"; layers.remove(rules) }
        layers.add(menu)
        layers.add(rules)
        assertTrue(layers.closeTop())
        assertEquals(listOf("rules"), closed)
        assertTrue(layers.closeTop())
        assertEquals(listOf("rules", "menu"), closed)
        assertFalse(layers.closeTop())
    }
}
