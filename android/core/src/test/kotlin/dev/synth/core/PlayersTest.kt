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
            override fun removeFromTable(member: String) { did.add("remove $member") }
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
        here(rohan, priya)
        players.invite(rohan)
        assertEquals(listOf("open table"), did)
        assertTrue(view.open)
        assertFalse(sent.any { it is PlayerCommand.InvitePlayer })
        table("me")
        assertTrue(PlayerCommand.InvitePlayer("p2") in sent)
        assertEquals(listOf(Asked("p2", "Rohan")), view.asked)
        players.handle(PlayerEvent.InviteAnswer("p2", "declined"))
        assertEquals("Rohan can't play just now.", view.status)
        assertEquals(emptyList(), view.asked)
    }

    @Test
    fun `somebody blocked leaves the list, and our table`() {
        here(rohan, priya)
        players.block("p2")
        assertEquals(PlayerCommand.BlockPlayer("p2"), sent.last())
        players.handle(PlayerEvent.PlayerBlocked("p2"))
        assertEquals(listOf(priya), view.players)
        assertFalse(did.any { it.startsWith("remove") })
        table("me", "guest")
        players.handle(PlayerEvent.PlayerBlocked("guest"))
        assertTrue("remove guest" in did)
    }

    @Test
    fun `news of an invite goes once it is read, and changes nothing else`() {
        here(rohan, priya)
        players.invite(rohan)
        table("me")
        players.invite(priya)
        players.handle(PlayerEvent.InviteAnswer("p2", "declined"))
        val before = view
        assertTrue(before.status.isNotEmpty())
        players.forgetNews()
        assertEquals(before.copy(status = ""), view)
    }

    @Test
    fun `the list is asked for again when somebody sits down, and has those who are here first`() {
        table("me")
        val before = sent.count { it is PlayerCommand.GetPlayers }
        table("me", "a")
        assertEquals(before + 1, sent.count { it is PlayerCommand.GetPlayers })
        here(priya, rohan)
        assertEquals(listOf("Rohan", "Priya"), view.inOrder.map { it.name })
    }

    @Test
    fun `no more invites than seats`() {
        table("me", "a", "b")
        players.invite(rohan)
        players.invite(entry("p9", "Dev"))
        assertEquals(1, sent.count { it is PlayerCommand.InvitePlayer })
        assertEquals("Every seat is taken or asked for.", view.status)
    }

    @Test
    fun `a table nobody comes to is closed again, unless its link is out or someone sits at it`() {
        fun askAndHearNo(vararg members: String) {
            did.clear()
            players.invite(rohan)
            table(*members)
            players.handle(PlayerEvent.InviteAnswer("p2", "declined"))
        }
        askAndHearNo("me")
        assertEquals("leave table", did.last())
        players.tableChanged(initialGameModel)
        assertFalse(view.open)
        assertEquals("Rohan can't play just now.", view.status)

        askAndHearNo("me", "guest")
        assertFalse("leave table" in did)
        players.share()
        table("me")
        players.invite(rohan)
        players.handle(PlayerEvent.InviteAnswer("p2", "no-answer"))
        assertFalse("leave table" in did)
    }

    @Test
    fun `a table opened with Play with friends stays`() {
        table("me")
        players.invite(rohan)
        players.handle(PlayerEvent.InviteAnswer("p2", "declined"))
        assertEquals(emptyList(), did)
        assertFalse(view.open)
    }

    @Test
    fun `sharing opens a table first`() {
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
        here(rohan, priya)
        assertEquals(PlayerCommand.LeaveInvite("p3"), sent.last())
        players.handle(PlayerEvent.InviteResult("p3", "left"))
        assertTrue(view.players.single { it.id == "p3" }.invited)
    }

    @Test
    fun `several are invited back at once`() {
        val waiting = listOf("p3" to "Priya", "p2" to "Rohan").map { (id, name) -> WaitingInvite(id, name, PlayerStatus.AWAY, 60) }
        players.handle(PlayerEvent.LeftInvites(waiting))
        assertEquals("Priya and one other wanted to play", view.card?.title)
        players.answer(true)
        here(rohan, priya)
        assertTrue(PlayerCommand.LeaveInvite("p3") in sent)
        assertEquals("open table", did.last())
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
        table("me", "a", "b", "c")
        players.tableChanged(initialGameModel.copy(phase = GamePhase.LOBBY, roomName = TABLE, seatNames = listOf("a", "b", "c", "d")))
        assertFalse(view.open)
    }

    @Test
    fun `how long ago, in words`() {
        assertEquals(
            listOf("just now", "1 min ago", "59 min ago", "1 hour ago", "23 hours ago", "yesterday", "13 days ago"),
            listOf(59, 60, 3599, 3600, 86_399, 86_400, 13 * 86_400).map(::agoWords),
        )
    }
}
