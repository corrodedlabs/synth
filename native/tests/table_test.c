/* The table's logic with no GPU or window: layout, moves, the two-step play. */
#include <math.h>
#include <stdio.h>
#include <string.h>

#include "table.h"
#include "touches.h"

static int failures;
#define CHECK(cond)                                                   \
    do {                                                              \
        if (!(cond)) {                                                \
            printf("%s:%d: failed: %s\n", __FILE__, __LINE__, #cond); \
            failures++;                                               \
        }                                                             \
    } while (0)

static char played[32];
static void on_play(void *user, const char *card)
{
    snprintf(played, sizeof played, "%s", card);
}

static TablePoint centre_of(Table *t, const char *name)
{
    TablePose pose;
    TablePoint q[4];
    bool ok = table_pose(t, table_card_index(name), &pose);
    CHECK(ok);
    table_card_corners(t, &pose, q);
    return (TablePoint){(q[0].x + q[1].x + q[2].x + q[3].x) / 4, (q[0].y + q[1].y + q[2].y + q[3].y) / 4};
}

/* The same numbers TableLayout.test.ts holds the web client to. */
static void test_layout(void)
{
    TableLayout phone = table_layout(390, 844);
    CHECK(fabsf(phone.seats[1].x - (390 - 52)) < 0.01f);
    CHECK(fabsf(phone.seats[2].x - 195) < 0.01f);
    CHECK(fabsf(phone.seats[2].y - 135.04f) < 0.01f);
    CHECK(fabsf(phone.hand_center.y - 844 * 0.78f) < 0.01f);
    CHECK(fabsf(phone.hand_card_scale - 1.12f) < 0.001f);
    TableLayout small = table_layout(360, 700);
    CHECK(fabsf(small.hand_card_scale - 1.08f) < 0.001f);
    TableLayout wide = table_layout(1280, 800);
    CHECK(fabsf(wide.hand_card_scale - 1) < 0.001f);
    CHECK(wide.table_card_scale < 1);
    TableLayout landscape = table_layout(844, 390);
    CHECK(fabsf(landscape.hand_card_scale - 0.68f) < 0.001f);
    /* A compact window squaring up gives back what the closer camera would add to its cards. */
    TableLayout folding = table_layout(673, 841);
    CHECK(fabsf(folding.hand_card_scale - 1.12f * 0.65f * 841 / 673) < 0.001f);
    TableLayout tall = table_layout(700, 900);
    CHECK(fabsf(tall.played[1].x - (700 - 134)) < 0.001f);
    TableLayout low = table_layout(841, 673);
    CHECK(fabsf(low.hand_center.y - (673 - 673 * 0.165f)) < 0.001f);
    TableLayout square = table_layout(700, 700);
    CHECK(fabsf(square.table_card_scale - 1.08f * 0.7f) < 0.001f);
}

/* GameState.ts's layTrick: each card of the trick lies in front of whoever threw it. The partner's lies just
 * under their ring, nearer it than ours, and the side seats sit level with the middle of the two. */
static void test_trick_fit(void)
{
    static const float sizes[][2] = {{360, 640}, {390, 844}, {430, 932}, {844, 390}, {1280, 800}, {673, 841}, {700, 700}};
    for (size_t i = 0; i < sizeof sizes / sizeof *sizes; i++) {
        float w = sizes[i][0], h = sizes[i][1];
        TableLayout base = table_layout(w, h), l = table_fitted_layout(w, h, 0, 0);
        float ring = l.seats[2].y, partner = l.played[2].y, ours = l.played[0].y;
        CHECK(partner - ring < ours - partner);
        CHECK(partner > ring + l.marker / 2);
        CHECK(partner < base.played[2].y);
        CHECK(ours <= base.played[0].y);
        /* level with the middle, or in a short window a little above it: Reveal trump goes under them */
        float middle = (partner + ours) / 2, level = l.seats[1].y;
        CHECK(h > 500 ? fabsf(level - middle) < 0.01f : level <= middle + 0.01f && level > middle - 20);
        for (int seat = 1; seat <= 3; seat += 2) {
            CHECK(l.seats[seat].y == level && l.played[seat].y == level);
            CHECK(l.seats[seat].x == base.seats[seat].x && l.played[seat].x == base.played[seat].x);
        }
        CHECK(l.seats[2].x == base.seats[2].x && l.seats[2].y == base.seats[2].y);

        /* The table lays its cards where the fitted layout says, and the partner's card clears their ring. */
        Table t;
        table_init(&t);
        table_resize(&t, w * 2, h * 2, 2);
        CHECK(fabsf(t.layout.played[2].y - partner) < 0.01f);
        TablePoint p = table_project(&t, t.played[2]);
        CHECK(fabsf(p.y / 2 - partner) < 1);
        table_command(&t, "place 2 hearts-J");
        TablePose pose;
        TablePoint q[4];
        CHECK(table_pose(&t, table_card_index("hearts-J"), &pose));
        table_card_corners(&t, &pose, q);
        for (int c = 0; c < 4; c++)
            CHECK(q[c].y / 2 > ring + l.marker / 2 + 4);
    }
}

/* Left, top, right and bottom of a card that is on the table, in CSS pixels. */
static void card_box(const Table *t, const char *name, float b[4])
{
    TablePose pose;
    TablePoint q[4];
    CHECK(table_pose(t, table_card_index(name), &pose));
    table_card_corners(t, &pose, q);
    float density = t->view_w / t->css_w;
    b[0] = b[1] = 1e9f;
    b[2] = b[3] = -1e9f;
    for (int i = 0; i < 4; i++) {
        b[0] = fminf(b[0], q[i].x / density);
        b[1] = fminf(b[1], q[i].y / density);
        b[2] = fmaxf(b[2], q[i].x / density);
        b[3] = fmaxf(b[3], q[i].y / density);
    }
}

static bool apart(const float a[4], const float b[4], float gap)
{
    return a[2] + gap <= b[0] || b[2] + gap <= a[0] || a[3] + gap <= b[1] || b[3] + gap <= a[1];
}

/* A phone on its side shows one trick: four cards round the middle, big enough to read, clear of each other, the
 * rings, the hand and Reveal trump, and each still on its player's side. */
static void test_sideways_trick(void)
{
    static const float sizes[][3] = {{832, 384, 47}, {640, 360, 0}, {640, 360, 47}, {800, 360, 0}, {915, 412, 0}, {932, 430, 0}, {450, 400, 0}, {412, 440, 0}, {960, 600, 0}, {1280, 800, 0}};
    static const char *trick[] = {"spades-J", "spades-9", "spades-A", "spades-K"};
    for (size_t i = 0; i < sizeof sizes / sizeof *sizes; i++) {
        float w = sizes[i][0], h = sizes[i][1];
        static Table t;
        table_init(&t);
        char line[64];
        snprintf(line, sizeof line, "cutout 0 %g", sizes[i][2]);
        table_command(&t, line);
        table_command(&t, "motion 0");
        table_resize(&t, w * 2, h * 2, 2);
        table_command(&t, "hand hearts-7 hearts-8 hearts-Q hearts-K hearts-10 hearts-A hearts-9");
        table_update(&t, 1);
        float b[4][4], hand[4], raised[4];
        for (int seat = 0; seat < 4; seat++) {
            snprintf(line, sizeof line, "place %d %s", seat, trick[seat]);
            table_command(&t, line);
        }
        table_update(&t, 2);
        card_box(&t, "hearts-K", hand);
        for (int seat = 0; seat < 4; seat++) {
            card_box(&t, trick[seat], b[seat]);
            for (int other = 0; other < seat; other++)
                CHECK(apart(b[seat], b[other], 8));
            for (int ring = 1; ring < 4; ring++) {
                TablePoint at = t.layout.seats[ring];
                float r[4] = {at.x - 26, at.y - 26, at.x + 26, at.y + 26};
                CHECK(apart(b[seat], r, 8));
            }
        }
        CHECK(b[0][3] + 8 <= hand[1]);
        CHECK(fabsf(t.layout.played[1].x + t.layout.played[3].x - w) < 0.01f);
        CHECK(fabsf(t.layout.seats[1].x + t.layout.seats[3].x - w) < 0.01f);
        CHECK(b[3][2] < w / 2 && b[1][0] > w / 2);
        if (h <= 430 && w > h) {
            CHECK(b[1][0] - b[3][2] < 150);
            CHECK(b[3][3] - b[3][1] > 50);
        }

        /* Reveal trump, at most 150 wide, 8 above a raised card. */
        table_command(&t, "legal hearts-K");
        table_update(&t, 3);
        card_box(&t, "hearts-K", hand);
        table_tap(&t, hand[0] + hand[2], hand[1] + hand[3], true);
        CHECK(t.last_tap.result == TABLE_TAP_RAISED);
        table_update(&t, 4);
        card_box(&t, "hearts-K", raised);
        CHECK(raised[1] >= t.layout.raised_top - 0.01f);
        CHECK(raised[1] < t.layout.raised_top + 5);
        float reveal[4] = {w / 2 - 75, t.layout.raised_top - 8 - 44, w / 2 + 75, t.layout.raised_top - 8};
        for (int seat = 1; seat < 4; seat++)
            CHECK(apart(b[seat], reveal, 7.9f));
    }
}

/* A cutout pushes the score down: the partner stays clear of it, and the trick follows them. */
static void test_cutout(void)
{
    static const float sizes[][2] = {{360, 640}, {360, 720}, {411, 891}, {800, 1280}, {891, 411}};
    static const float tops[] = {0, 24, 48, 76};
    for (size_t i = 0; i < sizeof sizes / sizeof *sizes; i++) {
        float w = sizes[i][0], h = sizes[i][1];
        TableLayout plain = table_fitted_layout(w, h, 0, 0);
        for (size_t k = 0; k < sizeof tops / sizeof *tops; k++) {
            TableLayout l = table_fitted_layout(w, h, tops[k], 0);
            if (w > h || plain.seats[2].y - 33 >= tops[k] + 59 + 12) {
                CHECK(!memcmp(&l, &plain, sizeof l));  /* the score has room, or is off to the side */
            } else {
                CHECK(l.seats[2].y - 33 >= tops[k] + 59 + 12 - 0.01f);
            }
            CHECK(l.played[2].y > l.seats[2].y + l.marker / 2);
            CHECK(l.played[0].y - l.played[2].y > (w > h ? 80 : 100));
            Table t;
            table_init(&t);
            char line[32];
            snprintf(line, sizeof line, "cutout %g 0", tops[k]);
            table_command(&t, line);
            table_resize(&t, w * 2, h * 2, 2);
            CHECK(!memcmp(&t.layout, &l, sizeof l));
        }
    }
    /* a small one moves nobody */
    CHECK(table_fitted_layout(411, 891, 30, 0).seats[2].y == table_layout(411, 891).seats[2].y);

    /* On a phone on its side, both side seats move in from it, whichever side it's on, and the trick stays put. */
    TableLayout plain = table_fitted_layout(832, 384, 0, 0), hole = table_fitted_layout(832, 384, 0, 47);
    CHECK(hole.seats[3].x - 35 >= 47);  /* half a name */
    CHECK(fabsf(hole.seats[3].x + hole.seats[1].x - 832) < 0.01f);
    CHECK(!memcmp(plain.played, hole.played, sizeof plain.played));
    static Table t;
    table_init(&t);
    table_command(&t, "cutout 0 47");
    table_resize(&t, 832 * 2, 384 * 2, 2);
    CHECK(!memcmp(&t.layout, &hole, sizeof hole));
}

static void test_names(void)
{
    CHECK(table_card_index("hearts-J") == 0);
    CHECK(table_card_index("spades-7") == 31);
    CHECK(table_card_index("clubs-10") == 2 * 8 + 3);
    CHECK(table_card_index("clubs-11") == -1);
    CHECK(table_card_index("hearts") == -1);
    char name[16];
    table_card_name(table_card_index("diamonds-Q"), name);
    CHECK(!strcmp(name, "diamonds-Q"));
    float uv[4];
    table_atlas_uv(TABLE_BACK, uv);
    CHECK(uv[0] > 2.0f / 6 && uv[2] < 3.0f / 6);
    CHECK(uv[1] > 5.0f / 6 && uv[3] < 1);
}

/* A point on the table lands back on the screen where the layout asked. */
static void test_projection(void)
{
    Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 3);
    for (int i = 0; i < 4; i++) {
        TablePoint p = table_project(&t, t.played[i]);
        CHECK(fabsf(p.x - t.layout.played[i].x * 3) < 1);
        CHECK(fabsf(p.y - t.layout.played[i].y * 3) < 1);
    }
    table_resize(&t, 2340, 1080, 3);
    for (int i = 0; i < 4; i++) {
        TablePoint p = table_project(&t, t.played[i]);
        CHECK(fabsf(p.x - t.layout.played[i].x * 3) < 1);
        CHECK(fabsf(p.y - t.layout.played[i].y * 3) < 1);
    }
}

static void test_deal_and_trick(void)
{
    Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 3);
    table_update(&t, 10);
    table_command(&t, "deal hearts-J spades-9 clubs-A diamonds-10");
    CHECK(t.hand_count == 4);
    TablePose pose;
    CHECK(table_pose(&t, table_card_index("hearts-J"), &pose));
    CHECK(!table_pose(&t, table_card_index("diamonds-10"), &pose));  /* still waiting its turn */
    table_update(&t, 12);
    CHECK(table_pose(&t, table_card_index("diamonds-10"), &pose));

    /* Fan runs left to right, and stays on screen. */
    TablePoint a = centre_of(&t, "hearts-J"), b = centre_of(&t, "diamonds-10");
    CHECK(a.x < b.x);
    CHECK(a.x > 0 && b.x < 1080);
    CHECK(a.y > 1400 && a.y < 2340);

    /* Our card leaves the fan; another's arrives. */
    table_command(&t, "play 0 hearts-J");
    CHECK(t.hand_count == 3);
    CHECK(t.trick_count == 1);
    table_command(&t, "play 1 hearts-A");
    CHECK(t.trick_count == 2);
    table_update(&t, 13);
    CHECK(t.cards[table_card_index("hearts-A")].state == CARD_TRICK);

    TablePoint at = centre_of(&t, "hearts-A");
    CHECK(fabsf(at.x - t.layout.played[1].x * 3) < 40);
    CHECK(fabsf(at.y - t.layout.played[1].y * 3) < 40);

    /* The winner shows first; then they're swept off; then they're gone. */
    table_command(&t, "trick 1");
    CHECK(t.trick_count == 2);
    table_update(&t, 13 + 0.3);
    CHECK(table_pose(&t, table_card_index("hearts-A"), &pose) && pose.glow > 0.5f);
    table_update(&t, 13 + 0.7);
    CHECK(t.trick_count == 0);
    CHECK(t.cards[table_card_index("hearts-A")].state == CARD_COLLECT);
    table_update(&t, 15);
    CHECK(t.cards[table_card_index("hearts-A")].state == CARD_NONE);

    /* Bad commands change nothing. */
    int hand = t.hand_count;
    table_command(&t, "play 7 hearts-A");
    table_command(&t, "play 1 nonsense");
    table_command(&t, "whatever 1 2");
    table_command(&t, "");
    CHECK(t.hand_count == hand);
    CHECK(t.trick_count == 0);

    table_command(&t, "reset");
    CHECK(t.hand_count == 0);
}

/* Every touch is logged, with why it didn't count as a tap. The rule here: 12 px, 0.45 s. */
static void test_touch_log(void)
{
    static TouchLog log;
    char json[4096];

    touch_log_event(&log, TOUCH_DOWN, 0, 100, 200, true, 1.0);
    touch_log_event(&log, TOUCH_UP, 0, 101, 201, true, 1.1);
    touch_log_event(&log, TOUCH_TAP, 0, 101, 201, true, 1.1);
    CHECK(log.total == 1 && log.log[0].tap);

    touch_log_event(&log, TOUCH_DOWN, 1, 300, 900, true, 2.0);
    touch_log_event(&log, TOUCH_MOVE, 1, 330, 900, true, 2.05);  /* a drag, even though it comes back */
    touch_log_event(&log, TOUCH_UP, 1, 301, 900, true, 2.1);
    CHECK(log.total == 2 && !log.log[1].tap && log.log[1].travel > 29);

    touch_log_event(&log, TOUCH_DOWN, 0, 50, 60, true, 3.0);
    touch_log_event(&log, TOUCH_UP, 0, 50, 60, true, 3.6);
    touch_log_event(&log, TOUCH_DOWN, 2, 10, 10, true, 4.0);
    touch_log_event(&log, TOUCH_CANCEL, 2, 10, 10, true, 4.1);
    touch_log_event(&log, TOUCH_UP, 3, 10, 10, true, 4.2);  /* no down: not a touch */
    CHECK(log.total == 4);

    touch_log_json(&log, 12, 0.45f, json, sizeof json);
    CHECK(strstr(json, "\"tap\":true,\"why\":\"\"") != NULL);
    CHECK(strstr(json, "\"why\":\"moved\"") != NULL);
    CHECK(strstr(json, "\"why\":\"held\"") != NULL);
    CHECK(strstr(json, "\"why\":\"cancelled\"") != NULL);
    CHECK(json[0] == '[' && json[strlen(json) - 1] == ']');

    /* The ring keeps the newest, oldest first; a tap marks only the touch that just lifted. */
    for (int i = 0; i < 20; i++) {
        touch_log_event(&log, TOUCH_DOWN, 0, (float)i, 0, false, 10.0 + i);
        touch_log_event(&log, TOUCH_UP, 0, (float)i, 0, false, 10.05 + i);
    }
    touch_log_event(&log, TOUCH_TAP, 0, 19, 0, false, 29.05);
    CHECK(log.total == 24);
    CHECK(log.log[23 % TOUCH_LOG_SIZE].tap && !log.log[22 % TOUCH_LOG_SIZE].tap);
    touch_log_json(&log, 12, 0.45f, json, sizeof json);
    const char *oldest = "[{\"t\":14.00,";  /* touches 8 to 23 of 24 */
    CHECK(strncmp(json, oldest, strlen(oldest)) == 0);

    /* Too small a buffer gives an empty array, not half a one. */
    char tiny[64];
    CHECK(touch_log_json(&log, 12, 0.45f, tiny, sizeof tiny) == 2 && !strcmp(tiny, "[]"));
}

static void test_tap(void)
{
    Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 3);
    t.on_play = on_play;
    table_update(&t, 1);
    table_command(&t, "hand hearts-J spades-9 clubs-A");
    table_update(&t, 2);

    played[0] = 0;
    TablePoint c = centre_of(&t, "spades-9");
    table_tap(&t, c.x, c.y, true);
    CHECK(!played[0]);  /* nothing is legal yet */
    CHECK(!t.cards[table_card_index("spades-9")].armed);

    CHECK(t.last_tap.result == TABLE_TAP_UNPLAYABLE);
    CHECK(t.last_tap.card == table_card_index("spades-9"));
    CHECK(t.taps == 1);
    /* The record holds the hand's bounds, which hold the tap. */
    CHECK(t.last_tap.fan[0] < c.x && c.x < t.last_tap.fan[2] && t.last_tap.fan[1] < c.y && c.y < t.last_tap.fan[3]);

    table_command(&t, "legal spades-9 hearts-J");
    table_tap(&t, c.x, c.y, true);
    CHECK(t.cards[table_card_index("spades-9")].armed);  /* first tap raises */
    CHECK(t.last_tap.result == TABLE_TAP_RAISED);
    CHECK(!played[0]);
    table_update(&t, 3);
    c = centre_of(&t, "spades-9");
    table_tap(&t, c.x, c.y, true);
    CHECK(!strcmp(played, "spades-9"));                  /* second commits */
    CHECK(t.last_tap.result == TABLE_TAP_PLAYED);

    /* A tap on an illegal card leaves things alone. */
    played[0] = 0;
    table_update(&t, 4);
    c = centre_of(&t, "clubs-A");
    table_tap(&t, c.x, c.y, true);
    CHECK(!played[0]);

    /* Raising one lowers another; a tap on the felt lowers it too. */
    TablePoint j = centre_of(&t, "hearts-J");
    table_tap(&t, j.x, j.y, true);
    CHECK(t.cards[table_card_index("hearts-J")].armed);
    table_tap(&t, 540, 200, true);
    CHECK(!t.cards[table_card_index("hearts-J")].armed);
    CHECK(t.last_tap.result == TABLE_TAP_LOWERED);
    CHECK(t.last_tap.card == -1);
    table_tap(&t, 540, 200, true);
    CHECK(t.last_tap.result == TABLE_TAP_FELT);

    /* If the turn passes while raised, it comes back down. */
    table_update(&t, 5);
    j = centre_of(&t, "hearts-J");
    table_tap(&t, j.x, j.y, true);
    CHECK(t.cards[table_card_index("hearts-J")].armed);
    table_command(&t, "legal");
    CHECK(!t.cards[table_card_index("hearts-J")].armed);

    /* The mouse plays in one go. */
    table_command(&t, "legal hearts-J");
    table_update(&t, 6);
    j = centre_of(&t, "hearts-J");
    table_tap(&t, j.x, j.y, false);
    CHECK(!strcmp(played, "hearts-J"));
}

static void test_drag_to_play(void)
{
    Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 3);
    t.on_play = on_play;
    table_update(&t, 1);
    table_command(&t, "hand hearts-J spades-9 clubs-A");
    table_command(&t, "legal spades-9 hearts-J");
    table_update(&t, 2);

    /* Dragging an illegal card does nothing. */
    played[0] = 0;
    TablePoint illegal = centre_of(&t, "clubs-A");
    table_pointer_down(&t, 1, illegal.x, illegal.y);
    table_pointer_move(&t, 1, illegal.x, illegal.y - 300, 36);
    CHECK(!t.dragging);
    CHECK(!table_pointer_up(&t, 1, illegal.x, illegal.y - 300));
    CHECK(!played[0]);

    /* Dragging a legal card upward and releasing above threshold plays it. */
    TablePoint c = centre_of(&t, "spades-9");
    table_pointer_down(&t, 2, c.x, c.y);
    table_pointer_move(&t, 2, c.x, c.y - 100, 36);
    CHECK(t.dragging && t.drag_card == table_card_index("spades-9"));
    CHECK(table_busy(&t, 2));
    TablePoint lifted = centre_of(&t, "spades-9");
    CHECK(lifted.y < c.y - 40);
    CHECK(table_pointer_up(&t, 2, c.x, c.y - 240));
    CHECK(!strcmp(played, "spades-9"));
    CHECK(t.last_tap.result == TABLE_TAP_PLAYED);
    CHECK(!t.dragging && t.drag_card == -1);

    /* Pulling a dragged card back down cancels cleanly without playing. */
    played[0] = 0;
    table_update(&t, 3);
    TablePoint h = centre_of(&t, "hearts-J");
    table_pointer_down(&t, 3, h.x, h.y);
    table_pointer_move(&t, 3, h.x, h.y - 120, 36);
    CHECK(t.dragging);
    CHECK(!table_pointer_up(&t, 3, h.x, h.y - 30));
    CHECK(!played[0]);
    CHECK(!t.dragging && t.drag_card == -1);

    /* Pointer cancel returns the card without playing. */
    table_update(&t, 4);
    h = centre_of(&t, "hearts-J");
    table_pointer_down(&t, 4, h.x, h.y);
    table_pointer_move(&t, 4, h.x, h.y - 180, 36);
    CHECK(t.dragging);
    table_pointer_cancel(&t, 4);
    CHECK(!played[0] && !t.dragging && t.drag_card == -1);
}

static void test_order_and_snapshot(void)
{
    Table t;
    table_init(&t);
    table_update(&t, 1);
    table_command(&t, "hand hearts-J spades-9 clubs-A");
    table_command(&t, "order clubs-A hearts-J");
    CHECK(t.hand_count == 3);
    CHECK(t.hand[0] == table_card_index("clubs-A"));
    CHECK(t.hand[2] == table_card_index("spades-9"));  /* the list missed it, so it isn't lost */

    /* A snapshot replaces the hand in place, and puts the trick straight there. */
    table_command(&t, "reset");
    table_command(&t, "hand diamonds-7");
    table_command(&t, "place 2 clubs-J");
    CHECK(t.hand_count == 1);
    CHECK(t.trick_count == 1);
    table_update(&t, 1.01);
    TablePoint at = centre_of(&t, "clubs-J");
    CHECK(fabsf(at.x - t.layout.played[2].x * 3) < 40);

    /* The table's fifth card can't overflow anything. */
    table_command(&t, "clear");
    const char *five[] = {"play 0 clubs-7", "play 1 clubs-8", "play 2 clubs-9", "play 3 clubs-10", "play 0 clubs-K"};
    for (int i = 0; i < 5; i++)
        table_command(&t, five[i]);
    CHECK(t.trick_count == 4);
    table_command(&t, "trick -1");
    CHECK(t.trick_count == 0);
}

/* The app was away, so the clock stood still while the plays queued up: they all land at the same moment. No
 * finished trick may stay on the table, and no card may go missing. */
static void test_queued_plays(void)
{
    static Table t;
    table_init(&t);
    table_update(&t, 10);
    table_command(&t, "hand hearts-J spades-9");
    static const char *queued[] = {
        "play 1 hearts-9", "play 2 hearts-A", "play 3 hearts-10", "play 0 hearts-J", "trick 0",
        "play 0 spades-9", "play 1 spades-A", "play 2 spades-10", "play 3 spades-K", "trick 0",
        "play 0 clubs-9", "play 1 clubs-A",
    };
    for (size_t i = 0; i < sizeof queued / sizeof *queued; i++)
        table_command(&t, queued[i]);
    CHECK(t.hand_count == 0);
    CHECK(t.trick_count == 2);
    CHECK(t.cards[table_card_index("clubs-9")].state == CARD_TRICK);
    CHECK(t.cards[table_card_index("clubs-A")].state == CARD_TRICK);
    table_update(&t, 20);
    int left = 0;
    for (int i = 0; i < TABLE_DECK; i++)
        left += t.cards[i].state != CARD_NONE;
    CHECK(left == 2);
}

/* Reduced motion: every step puts its cards where they belong at once, and nothing is left moving. */
static void test_reduced_motion(void)
{
    static Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 2.81f);
    table_command(&t, "pacing 0 900 0 0");
    table_command(&t, "motion 0");
    table_update(&t, 10);
    static const char *steps[] = {
        "deal hearts-J spades-9 clubs-A diamonds-10", "legal hearts-J", "order clubs-A hearts-J spades-9 diamonds-10",
        "play 1 hearts-9", "play 0 hearts-J",
    };
    for (size_t i = 0; i < sizeof steps / sizeof *steps; i++) {
        table_command(&t, steps[i]);
        CHECK(!table_busy(&t, t.now));
    }
    table_command(&t, "trick 0");
    TablePose pose;
    CHECK(table_pose(&t, table_card_index("hearts-J"), &pose) && pose.glow > 0.99f);
    table_update(&t, 10.9);
    CHECK(!table_pose(&t, table_card_index("hearts-J"), &pose));
    CHECK(!table_busy(&t, t.now));

    /* And back: with motion on, a play travels again. */
    table_command(&t, "motion 1");
    table_command(&t, "pacing 400 700 600 100");
    table_command(&t, "play 2 hearts-A");
    CHECK(table_busy(&t, t.now));
}

/* A played card arcs and bounces, and busy lasts until it has settled. */
static void test_flight(void)
{
    static Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 2.81f);
    table_command(&t, "pacing 400 700 600 100");
    table_command(&t, "play 1 hearts-J");
    table_update(&t, 10);
    table_command(&t, "play 2 hearts-9");
    int card = t.trick[1];
    double start = t.cards[card].flight_start, end = t.cards[card].flight_end;
    CHECK(end > start);
    float settled_y = t.cards[card].y.to, settled_scale = t.cards[card].scale.to;

    TablePose mid;
    table_update(&t, start + (end - start) * 0.5);
    CHECK(table_pose(&t, card, &mid));
    /* Halfway it's higher than a straight line could put it, with the tween still short of its target. */
    CHECK(mid.position.y > anim_value(&t.cards[card].y, t.now) + 0.2f);

    TablePose landing;
    table_update(&t, end + 0.08);
    CHECK(table_pose(&t, card, &landing));
    CHECK(landing.scale < settled_scale);
    CHECK(fabsf(landing.position.y - settled_y) < 0.001f);
    CHECK(table_busy(&t, t.now));

    TablePose rest;
    table_update(&t, end + 1);
    CHECK(table_pose(&t, card, &rest));
    CHECK(fabsf(rest.scale - settled_scale) < 0.001f);
    CHECK(!table_busy(&t, t.now));
}

/* Only the cards you can play stand proud of the fan. */
static void test_legal_lift(void)
{
    static Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 2.81f);
    table_command(&t, "deal hearts-J spades-9");
    table_update(&t, 10);
    int legal = t.hand[0], other = t.hand[1];
    float before = t.cards[legal].y.to, other_before = t.cards[other].y.to;
    table_command(&t, "legal hearts-J");
    CHECK(t.cards[legal].y.to > before + 0.05f);
    CHECK(fabsf(t.cards[other].y.to - other_before) < 0.001f);
    table_command(&t, "legal");
    CHECK(fabsf(t.cards[legal].y.to - before) < 0.001f);
}

/* The clip matrix of a shadow, back to where its centre lands on screen. */
static TablePoint shadow_centre(const Table *t, const TableShadow *shadow)
{
    const float *m = shadow->clip.m;
    return (TablePoint){(m[12] / m[15] * 0.5f + 0.5f) * t->view_w, (m[13] / m[15] * 0.5f + 0.5f) * t->view_h};
}

/* The shadows hug the cards like the web's, and a fan's lie side by side instead of stacking up. */
static void test_shadow(void)
{
    static Table t;
    table_init(&t);
    table_resize(&t, 1080, 2340, 2.81f);
    table_command(&t, "deal hearts-J spades-9 clubs-A diamonds-10");
    table_update(&t, 10);

    TablePose first, second, last;
    CHECK(table_pose(&t, t.hand[0], &first));
    CHECK(table_pose(&t, t.hand[1], &second));
    CHECK(table_pose(&t, t.hand[3], &last));
    TableShadow whole = table_card_shadow(&t, &last, NULL, true, 0.02f);
    TableShadow trimmed = table_card_shadow(&t, &first, &second, true, 0.02f);
    CHECK(fabsf(whole.half_w * 2 - 0.6f * last.scale) < 0.02f);
    CHECK(trimmed.half_w < whole.half_w * 0.8f);
    CHECK(trimmed.half_w > 0.05f);

    /* The trimmed shadow keeps to its card's left, and a card's shadow falls just below it on screen. */
    TableShadow untrimmed = table_card_shadow(&t, &first, NULL, true, 0.02f);
    CHECK(shadow_centre(&t, &trimmed).x < shadow_centre(&t, &untrimmed).x);
    TablePoint corners[4];
    table_card_corners(&t, &first, corners);
    float bottom = 0, top = 1e9f;
    for (int i = 0; i < 4; i++) {
        bottom = corners[i].y > bottom ? corners[i].y : bottom;
        top = corners[i].y < top ? corners[i].y : top;
    }
    float shadow_y = shadow_centre(&t, &untrimmed).y;
    CHECK(shadow_y > top + (bottom - top) * 0.5f);
    CHECK(shadow_y < bottom);

    /* On a phone on its side, a card of the trick lies on its shadow: only a sliver shows below it. */
    table_resize(&t, 832 * 2, 384 * 2, 2);
    table_command(&t, "place 3 clubs-K");
    table_update(&t, 11);
    TablePose played_card;
    CHECK(table_pose(&t, table_card_index("clubs-K"), &played_card));
    TableShadow under = table_card_shadow(&t, &played_card, NULL, false, 0);
    table_card_corners(&t, &played_card, corners);
    const float *m = under.clip.m;
    float sw = m[15] - m[3] / 2 - m[7] / 2;
    float left = ((m[12] - m[0] / 2 - m[4] / 2) / sw * 0.5f + 0.5f) * t.css_w, low = ((m[13] - m[1] / 2 - m[5] / 2) / sw * 0.5f + 0.5f) * t.css_h;
    CHECK(fabsf(left - corners[0].x / 2) < 3);
    CHECK(low > corners[0].y / 2 && low < corners[0].y / 2 + 9);

    table_resize(&t, 1080, 2340, 2.81f);
    /* A card still flying far from the one it lies over keeps its whole shadow. */
    TablePose far = second;
    far.position.x += 5;
    CHECK(fabsf(table_card_shadow(&t, &first, &far, true, 0.02f).half_w - untrimmed.half_w) < 0.001f);
}

/* An idle table draws nothing, so busy has to cover every move and end when the moves do. */
static void test_busy(void)
{
    static Table t;
    table_init(&t);
    table_update(&t, 1);
    CHECK(!table_busy(&t, 1));
    table_command(&t, "deal hearts-J spades-9");
    CHECK(table_busy(&t, 1));
    table_update(&t, 10);
    CHECK(!table_busy(&t, 10));
    table_command(&t, "play 1 clubs-A");
    CHECK(table_busy(&t, 10));
    table_update(&t, 20);
    CHECK(!table_busy(&t, 20));
    table_command(&t, "trick 1");
    CHECK(table_busy(&t, 20));
    table_update(&t, 30);  /* the reveal ends and the sweep begins */
    CHECK(table_busy(&t, 30));
    table_update(&t, 40);
    CHECK(!table_busy(&t, 40));
}

/* The dealer's shuffle: face-down cards only, off every seat's name and the score, set aside between rounds. */
static int backs_on_table(Table *t, float css_w, float css_h, int *crossing)
{
    int n = 0;
    float density = t->view_w / t->css_w;
    for (int i = 0; i < TABLE_DECK; i++) {
        TablePose pose;
        if (!table_back_pose(t, i, &pose))
            continue;
        n++;
        TablePoint q[4];
        table_card_corners(t, &pose, q);
        float l = 1e9f, top = 1e9f, r = -1e9f, b = -1e9f;
        for (int k = 0; k < 4; k++) {
            float x = q[k].x / density, y = q[k].y / density;
            l = x < l ? x : l;
            r = x > r ? x : r;
            top = y < top ? y : top;
            b = y > b ? y : b;
        }
        bool off = l < 0 || top < 64 || r > css_w || b > css_h;
        for (int seat = 1; seat < 4; seat++) {
            TablePoint s = t->layout.seats[seat];
            float ring = t->layout.marker / 2;
            /* the partner's name and call sit either side of their ring, the others' names below theirs */
            off = off || (seat == 2 ? l < s.x + ring + 140 && r > s.x - ring - 80 && top < s.y + ring + 2 && b > s.y - ring - 2
                                    : l < s.x + 60 && r > s.x - 60 && top < s.y + 58 && b > s.y - 45);
        }
        if (off)
            (*crossing)++;
    }
    return n;
}

static void test_shuffle(void)
{
    CHECK(table_dealer_seat(0) == 3);
    CHECK(table_dealer_seat(1) == 0);
    CHECK(table_dealer_seat(2) == 1);
    static const float sizes[][2] = {{360, 640}, {390, 844}, {412, 915}, {844, 390}, {1280, 800}};
    for (size_t s = 0; s < sizeof sizes / sizeof *sizes; s++) {
        for (int first = 0; first < 4; first++) {
            static Table t;
            table_init(&t);
            table_resize(&t, sizes[s][0] * 3, sizes[s][1] * 3, 3);
            table_update(&t, 1);
            table_command(&t, "shuffle bad");
            CHECK(!table_busy(&t, 1));
            table_command(&t, first == 0 ? "shuffle 0 1450 650" : first == 1 ? "shuffle 1 1450 650"
                              : first == 2 ? "shuffle 2 1450 650" : "shuffle 3 1450 650");
            CHECK(table_busy(&t, 1));
            int crossing = 0, most = 0;
            for (double at = 1; at <= 3.1; at += 0.02) {
                table_update(&t, at);
                int n = backs_on_table(&t, sizes[s][0], sizes[s][1], &crossing);
                most = n > most ? n : most;
            }
            CHECK(most == TABLE_DECK);
            if (crossing)
                printf("size %.0fx%.0f first %d: %d card frames cross a name or the score\n", sizes[s][0], sizes[s][1], first, crossing);
            CHECK(crossing == 0);
            /* the round is over: 16 set aside, nothing drawn, nothing busy */
            table_update(&t, 3.2);
            CHECK(t.back_stack_count == 16);
            CHECK(backs_on_table(&t, sizes[s][0], sizes[s][1], &crossing) == 0);
            CHECK(!table_busy(&t, 3.2));
            table_command(&t, "deal hearts-J spades-9 clubs-A diamonds-10");
            table_update(&t, 5);
            table_command(&t, "reset");
            table_command(&t, first == 0 ? "dealround 0 650" : first == 1 ? "dealround 1 650"
                              : first == 2 ? "dealround 2 650" : "dealround 3 650");
            table_update(&t, 5.05);
            CHECK(backs_on_table(&t, sizes[s][0], sizes[s][1], &crossing) == 16);
            for (double at = 5.05; at <= 5.7; at += 0.02) {
                table_update(&t, at);
                backs_on_table(&t, sizes[s][0], sizes[s][1], &crossing);
            }
            CHECK(crossing == 0);
            CHECK(t.back_stack_count == 0);
            /* our cards arriving end the show at once */
            table_command(&t, "deal spades-K hearts-Q clubs-8 diamonds-7");
            CHECK(backs_on_table(&t, sizes[s][0], sizes[s][1], &crossing) == 0);
        }
    }
    /* A snapshot (or a rejoin) has no deck to deal the second round from. */
    static Table t;
    table_init(&t);
    table_update(&t, 1);
    table_command(&t, "shuffle 0 1450 650");
    table_command(&t, "hand hearts-J spades-9 clubs-A diamonds-10");
    table_command(&t, "dealround 0 650");
    table_update(&t, 1.2);
    int crossing = 0;
    CHECK(backs_on_table(&t, 390, 844, &crossing) == 0);
    CHECK(!table_busy(&t, 1.2));
}

/* A screen reader looks for the cards where they are drawn. */
static void test_fan_bounds(void)
{
    static const float sizes[][2] = {{360, 640}, {411, 914}, {914, 411}, {1280, 800}};
    float b[TABLE_MAX_HAND][4];
    for (size_t s = 0; s < sizeof sizes / sizeof *sizes; s++) {
        static Table t;
        table_init(&t);
        table_command(&t, "motion 0");
        table_resize(&t, sizes[s][0] * 2, sizes[s][1] * 2, 2);
        table_command(&t, "hand hearts-J clubs-9 spades-A diamonds-7 clubs-K");
        table_update(&t, 1);
        CHECK(table_fan_bounds(sizes[s][0], sizes[s][1], 5, b) == 5);
        static const char *names[] = {"hearts-J", "clubs-9", "spades-A", "diamonds-7", "clubs-K"};
        for (int i = 0; i < 5; i++) {
            TablePoint c = centre_of(&t, names[i]);
            CHECK(fabsf((b[i][0] + b[i][2]) / 2 - c.x / 2) < 1);
            CHECK(fabsf((b[i][1] + b[i][3]) / 2 - c.y / 2) < 1);
            CHECK(i == 0 || b[i][0] > b[i - 1][0]);
        }
    }
    CHECK(table_fan_bounds(360, 640, 0, b) == 0);
    CHECK(table_fan_bounds(360, 640, 9, b) == 0);
}

int main(void)
{
    test_fan_bounds();
    test_shuffle();
    test_busy();
    test_shadow();
    test_flight();
    test_legal_lift();
    test_layout();
    test_cutout();
    test_trick_fit();
    test_sideways_trick();
    test_names();
    test_projection();
    test_deal_and_trick();
    test_tap();
    test_drag_to_play();
    test_touch_log();
    test_order_and_snapshot();
    test_queued_plays();
    test_reduced_motion();
    printf(failures ? "%d failed\n" : "all passed\n", failures);
    return failures ? 1 : 0;
}
