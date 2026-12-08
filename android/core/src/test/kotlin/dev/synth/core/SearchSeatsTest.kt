// Port of the searchSeats and secondsShown cases in app/src/ui/HudModel.test.ts.
package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals

class SearchSeatsTest {
    @Test
    fun `seats us alone at the bottom with three empty seats`() {
        assertEquals(
            listOf(
                SearchSeat(0, "Asha", true),
                SearchSeat(2, null, false),
                SearchSeat(1, null, false),
                SearchSeat(3, null, false),
            ),
            searchSeats(1, emptyList(), listOf("Asha")),
        )
    }

    @Test
    fun `puts the first person found across the table, leaving our own name out`() {
        val seats = searchSeats(2, listOf("asha", "Birju"), listOf("Asha", "asha"))
        assertEquals(listOf("Asha", "Birju", null, null), seats.map { it.name })
    }

    @Test
    fun `takes the names as they are when ours isn't among them`() {
        val seats = searchSeats(3, listOf("Birju", "Chitra"), listOf("Asha"))
        assertEquals(listOf("Asha", "Birju", "Chitra", null), seats.map { it.name })
    }

    @Test
    fun `keeps someone who shares our name`() {
        val seats = searchSeats(3, listOf("Asha", "Asha", "Birju"), listOf("Asha"))
        assertEquals(listOf("Asha", "Asha", "Birju", null), seats.map { it.name })
    }

    @Test
    fun `still shows a seat for someone found without a name`() {
        val seats = searchSeats(2, emptyList(), listOf("Asha"))
        assertEquals(listOf("Asha", "Player", null, null), seats.map { it.name })
    }

    @Test
    fun `never seats more than four`() {
        assertEquals(4, searchSeats(6, listOf("A", "B", "C", "D", "E"), listOf("Z")).count { it.name != null })
    }

    @Test
    fun `an empty name of ours shows as You`() {
        assertEquals("You", searchSeats(1, emptyList(), listOf("", "player")).first().name)
    }

    @Test
    fun `counts down from the server's figure between messages`() {
        assertEquals(10, secondsShown(10, 0))
        assertEquals(10, secondsShown(10, 400))
        assertEquals(9, secondsShown(10, 1000))
        assertEquals(1, secondsShown(10, 9_500))
    }

    @Test
    fun `stops at zero`() {
        assertEquals(0, secondsShown(3, 10_000))
        assertEquals(0, secondsShown(0, 0))
    }

    @Test
    fun carriesEachFoundPlayersMemberIdAndFindsUsByOurs() {
        val seats = searchSeats(
            2,
            listOf("Asha", "Birju"),
            listOf("Someone else"),
            listOf("asha-aaaaaa@game.local", "birju-bbbbbb@game.local"),
            "asha-aaaaaa@game.local",
        )
        assertEquals("asha-aaaaaa@game.local", seats[0].member)
        val across = seats.first { it.view == 2 }
        assertEquals("Birju", across.name)
        assertEquals("birju-bbbbbb@game.local", across.member)
    }
}
