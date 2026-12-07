// Port of searchSeats and secondsShown in app/src/ui/HudModel.ts. Keep the two in step.
package dev.synth.core

import kotlin.math.ceil

// The search screen's four seats: us at the bottom, then whoever the server
// has found, across the table first. Its names may or may not include ours, so
// one name that is ours is taken out; selfNames are the spellings we might go
// by (what we typed first, then the name the server makes from our id).
// members are the same people's ids in the same order, when the server sends
// them: with our own id among them, that is how we find ourselves.
data class SearchSeat(
    val view: PlayerIndex,
    val name: String?, // null: nobody yet
    val self: Boolean,
    val member: String? = null, // their member id, when known
)

private val FOUND_VIEWS = listOf(2, 1, 3)

fun searchSeats(
    found: Int,
    names: List<String>,
    selfNames: List<String>,
    members: List<String> = emptyList(),
    selfMember: String? = null,
): List<SearchSeat> {
    val paired = members.size == names.size
    val others = names.mapIndexed { index, name -> name to (if (paired) members[index] else null) }.toMutableList()
    val mine = selfNames.map { it.trim().lowercase() }
    val byId = if (selfMember == null) -1 else others.indexOfFirst { it.second == selfMember }
    val ours = if (byId >= 0) byId else others.indexOfFirst { it.first.trim().lowercase() in mine }
    if (ours >= 0 && others.size >= found) others.removeAt(ours)
    val count = (found - 1).coerceIn(0, 3)
    val seated = List(count) { others.getOrNull(it) ?: ("Player" to null) }
    val seats = mutableListOf(SearchSeat(0, selfNames.firstOrNull()?.ifEmpty { null } ?: "You", true, selfMember))
    FOUND_VIEWS.forEachIndexed { index, view ->
        val other = seated.getOrNull(index)
        seats.add(SearchSeat(view, other?.first, false, other?.second))
    }
    return seats
}

// Whole seconds left, counted down from the server's last word: never below
// zero, and never above what it said.
fun secondsShown(secondsLeft: Int, elapsedMs: Long): Int =
    maxOf(0, minOf(secondsLeft, ceil(secondsLeft - elapsedMs / 1000.0).toInt()))
