package dev.synth.app

import android.content.Context
import android.content.ContextWrapper
import android.content.SharedPreferences
import dev.synth.core.LeftSeat
import dev.synth.core.StoredLobby
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNull
import kotlin.test.assertTrue

/** What the app remembers after it is closed: a second store reads what the first one wrote. */
class PrefsStoreTest {
    private val phone = object : ContextWrapper(null) {
        val files = mutableMapOf<String?, SharedPreferences>()
        override fun getSharedPreferences(name: String?, mode: Int) = files.getOrPut(name) { MemoryPreferences() }
    }

    private fun store(): PrefsStore = PrefsStore(phone as Context)

    @Test
    fun `a new phone knows nothing, and diagnostics are on`() {
        val store = store()
        assertNull(store.playerId)
        assertNull(store.activeMatch)
        assertNull(store.lobby)
        assertNull(store.left)
        assertTrue(store.diagnostics)
    }

    @Test
    fun `the player, the match and the settings are kept`() {
        store().apply { playerId = "k3x9"; playerKey = "secret"; playerName = "മീര"; tableTag = "x7k"; activeMatch = "m@game.local"; diagnostics = false }
        val again = store()
        assertEquals(listOf("k3x9", "secret", "മീര", "x7k", "m@game.local"),
            listOf(again.playerId, again.playerKey, again.playerName, again.tableTag, again.activeMatch))
        assertEquals(false, again.diagnostics)
    }

    @Test
    fun `the waiting table is kept, then forgotten`() {
        val table = StoredLobby("m@game.local", "Meera's table #x7k (2)", 1_700_000_000_000)
        store().lobby = table
        assertEquals(table, store().lobby)
        store().lobby = null
        assertNull(store().lobby)
    }

    @Test
    fun `a match or table left while offline is kept, then forgotten`() {
        for (seat in listOf(LeftSeat("m@game.local", null, 5, false), LeftSeat("m@game.local", "Ravi's table #abc", 7, true))) {
            store().left = seat
            assertEquals(seat, store().left)
        }
        store().left = null
        assertNull(store().left)
    }
}

internal class MemoryPreferences : SharedPreferences, SharedPreferences.Editor {
    private val values = mutableMapOf<String, Any?>()

    override fun getAll() = values
    override fun getString(key: String, default: String?) = values[key] as String? ?: default
    override fun getStringSet(key: String, default: MutableSet<String>?) = default
    override fun getInt(key: String, default: Int) = values[key] as Int? ?: default
    override fun getLong(key: String, default: Long) = values[key] as Long? ?: default
    override fun getFloat(key: String, default: Float) = values[key] as Float? ?: default
    override fun getBoolean(key: String, default: Boolean) = values[key] as Boolean? ?: default
    override fun contains(key: String) = key in values
    override fun edit() = this
    override fun registerOnSharedPreferenceChangeListener(l: SharedPreferences.OnSharedPreferenceChangeListener?) = Unit
    override fun unregisterOnSharedPreferenceChangeListener(l: SharedPreferences.OnSharedPreferenceChangeListener?) = Unit

    private fun put(key: String, value: Any?) = apply { if (value == null) values.remove(key) else values[key] = value }
    override fun putString(key: String, value: String?) = put(key, value)
    override fun putStringSet(key: String, value: MutableSet<String>?) = put(key, value)
    override fun putInt(key: String, value: Int) = put(key, value)
    override fun putLong(key: String, value: Long) = put(key, value)
    override fun putFloat(key: String, value: Float) = put(key, value)
    override fun putBoolean(key: String, value: Boolean) = put(key, value)
    override fun remove(key: String) = put(key, null)
    override fun clear() = apply { values.clear() }
    override fun commit() = true
    override fun apply() = Unit
}
