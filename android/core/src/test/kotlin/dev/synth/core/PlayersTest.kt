package dev.synth.core

import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNull
import kotlin.test.assertTrue

private const val TABLE = "Asha's table #t4g"

class PlayersTest {
    private val sent = mutableListOf<PlayerCommand>()
    private val did = mutableListOf<String>()
    private var online = true
    private var home = true
    private var clock = 1_000L
    private val players = Players(
        object : PlayersHost {
            override fun send(command: PlayerCommand): Boolean = online.also { if (it) sent.add(command) }
            override fun connect() { did.add("connect") }
            override fun openTable() { did.add("open table") }
            override fun leaveTable() { did.add("leave table") }
            override fun joinTable(roomName: String) { did.add("join $roomName") }
            override fun shareTable(roomName: String) { did.add("share $roomName") }
            override fun atHome() = home
            override fun chime() {}
            override fun say(text: String) {}
        },
        now = { clock },
    ) {}
    private val view get() = players.view

    private fun entry(id: String, name: String, status: PlayerStatus = PlayerStatus.AVAILABLE) =
        PlayerEntry(id, name, status, 0, together = false, invited = false)
    private val rohan = entry("p2", "Rohan")
    private val priya = entry("p3", "Priya", PlayerStatus.AWAY)
    private fun here(vararg entries: PlayerEntry) =
        players.handle(PlayerEvent.Players(PlayerSelf("p1", "Asha", true), entries.toList()))
    private fun table(vararg members: String) = players.tableChanged(
        initialGameModel.copy(phase = GamePhase.LOBBY, roomName = TABLE, members = members.toList(), isHost = true),
    )
    private fun invited(number: Int, seconds: Int = 45) =
        PlayerEvent.Invited(number, "p2", "Rohan", "Rohan's table #x1", 2, 2, seconds)

    @Test
    fun `an invite waits for our table, and shows until it is answered`() {
        players.open()
        here(rohan, priya)
        players.invite(rohan)
        assertEquals(listOf("connect", "open table"), did)
        assertFalse(sent.any { it is PlayerCommand.InvitePlayer })
        table("me")
        assertTrue(PlayerCommand.InvitePlayer("p2") in sent)
        assertEquals(listOf(Asked("p2", "Rohan", 1_000, 46_000)), view.asked)
        assertEquals(emptyList(), view.here)
        players.handle(PlayerEvent.InviteAnswer("p2", "declined"))
        assertEquals("Rohan can't play just now.", view.status)
        assertEquals(listOf("Rohan"), view.here.map { it.name })
    }

    @Test
    fun `who said yes shows at the table alone`() {
        players.open()
        table("me")
        here(rohan)
        players.invite(rohan)
        players.handle(PlayerEvent.InviteAnswer("p2", "accepted"))
        here(rohan.copy(status = PlayerStatus.AT_TABLE))
        assertEquals(emptyList(), view.here)
        // they have left our table since, and sit at nobody's
        here(rohan)
        assertEquals(1, view.here.size)
    }

    @Test
    fun `no more invites than seats`() {
        players.open()
        table("me", "a", "b")
        players.invite(rohan)
        players.invite(entry("p9", "Dev"))
        assertEquals(1, sent.count { it is PlayerCommand.InvitePlayer })
        assertEquals("Every seat is taken or asked for.", view.status)
    }

    @Test
    fun `going back closes a table nobody came to, and keeps one with a guest`() {
        players.open()
        table("me")
        players.goBack()
        assertEquals("leave table", did.last())
        players.open()
        table("me", "guest")
        players.goBack()
        assertEquals("connect", did.last())
    }

    @Test
    fun `sharing opens a table first`() {
        players.open()
        players.share()
        assertEquals("open table", did.last())
        table("me")
        assertEquals("share $TABLE", did.last())
    }

    @Test
    fun `live invites come one at a time, and run out`() {
        players.handle(invited(7))
        players.handle(invited(8, seconds = 10))
        players.handle(invited(9))
        assertEquals("Rohan invites you", view.card?.title)
        assertEquals("Quick match · 2 of 4 seated", view.card?.detail)
        clock += 11_000
        players.answer(false)
        assertEquals(PlayerCommand.DeclineInvite(7), sent.last())
        assertEquals(9, (view.card as InviteCard.Live).invite.invite)
        players.handle(PlayerEvent.InviteOver(9))
        assertNull(view.card)
    }

    @Test
    fun `yes sits us down at their table`() {
        players.open()
        players.handle(invited(7))
        players.answer(true)
        assertEquals("join Rohan's table #x1", did.last())
        assertFalse(view.open)
        assertFalse(sent.any { it is PlayerCommand.DeclineInvite })
    }

    @Test
    fun `a left invite waits for the start screen, and shows once`() {
        home = false
        players.handle(PlayerEvent.LeftInvites(listOf(WaitingInvite("p3", "Priya", PlayerStatus.AWAY, 7200))))
        assertNull(view.card)
        home = true
        players.showNext()
        assertEquals("Priya wanted to play", view.card?.title)
        assertEquals("2 hours ago", view.card?.detail)
        assertEquals(PlayerCommand.SeenLeftInvite("p3"), sent.last())
        players.answer(false)
        players.showNext()
        assertNull(view.card)
    }

    @Test
    fun `inviting back asks who is here, and leaves an invite for who isn't`() {
        players.handle(PlayerEvent.LeftInvites(listOf(WaitingInvite("p3", "Priya", PlayerStatus.AWAY, 60))))
        players.answer(true)
        assertTrue(view.open)
        here(rohan, priya)
        assertEquals(PlayerCommand.LeaveInvite("p3"), sent.last())
        players.handle(PlayerEvent.InviteResult("p3", "left"))
        assertTrue(view.recent.single().invited)
    }

    @Test
    fun `several left invites open the list`() {
        val waiting = listOf("Priya", "Dev", "Meera").mapIndexed { i, name -> WaitingInvite("p$i", name, PlayerStatus.AWAY, 60) }
        players.handle(PlayerEvent.LeftInvites(waiting))
        assertEquals("Priya and 2 others wanted to play", view.card?.title)
        players.answer(true)
        here(priya)
        assertFalse(sent.any { it is PlayerCommand.LeaveInvite })
    }

    @Test
    fun `an invite taken from its notification doesn't come back as a card`() {
        home = false
        players.handle(PlayerEvent.LeftInvites(listOf(WaitingInvite("p3", "Priya", PlayerStatus.AT_TABLE, 60))))
        players.answeredElsewhere()
        assertEquals(PlayerCommand.SeenLeftInvite("p3"), sent.last())
        home = true
        players.showNext()
        assertNull(view.card)
    }

    @Test
    fun `losing the connection forgets what was live`() {
        players.open()
        table("me")
        players.invite(rohan)
        players.handle(invited(7))
        players.handle(PlayerEvent.PlayersOnline(3))
        players.offline()
        assertNull(view.card)
        assertNull(view.online)
        assertEquals(emptyList(), view.asked)
        online = false
        players.leaveInvite("p3")
        assertEquals("Still connecting. Try again.", view.status)
    }

    @Test
    fun `a match closes the screen`() {
        players.open()
        table("me", "a", "b", "c")
        players.tableChanged(initialGameModel.copy(phase = GamePhase.LOBBY, roomName = TABLE, seatNames = listOf("a", "b", "c", "d")))
        assertFalse(view.open)
    }

    @Test
    fun `blocking also says no`() {
        players.handle(invited(7))
        players.block()
        assertEquals(listOf(PlayerCommand.BlockPlayer("p2"), PlayerCommand.DeclineInvite(7)), sent)
    }

    @Test
    fun `how long ago, in words`() {
        assertEquals(
            listOf("just now", "1 min ago", "59 min ago", "1 hour ago", "23 hours ago", "yesterday", "13 days ago"),
            listOf(59, 60, 3599, 3600, 86_399, 86_400, 13 * 86_400).map(::agoWords),
        )
    }
}
