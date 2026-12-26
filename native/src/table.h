#pragma once

/* The 28 table: where each card is and how it moves. Kotlin (or the desktop demo) drives it with text
 * commands, the same presentation steps the web client's GameState performs; the server's rules never
 * come near this. This file needs no GPU or window, so the tests run it directly.
 *
 * Commands, one per line:
 *   reset                                  clear the table
 *   seats <us>|<right>|<top>|<left>        names by view seat, '|'-separated
 *   shuffle <first> <shuffle ms> <round ms>  the dealer (on the first bidder's left) gathers, gives two
 *                                          overhand shuffles and a cut, then deals a packet of four face down
 *                                          to each seat from <first>. The 16 left are set aside.
 *   dealround <first> <round ms>           the set-aside 16 go round as the second packets
 *   deal <card> <card> ...                 cards arrive in the fan, staggered
 *   hand <card> ...                        the fan is exactly these, in place (a reconnect's snapshot)
 *   order <card> ...                       rearrange the fan
 *   legal <card> ...                       only these may be played; with none, nothing may
 *   play <seat> <card>                     a card goes to the trick, from the fan or from the seat
 *   place <seat> <card>                    the same, without travelling (a snapshot)
 *   active <seat>                          whose turn; -1 for nobody
 *   trick <seat>                           show the winner, then sweep to them; -1 just clears
 *   clear                                  the trick disappears at once
 *   pacing <travel> <reveal> <collect> <stagger>   milliseconds
 *   cutout <top> <side>                    what the camera's cutout takes, in dp: above the score, and the larger of
 *                                          the left and the right; 0 to begin with
 *   motion <0|1>                           0: reduced motion, so cards are at once where they belong
 *   density <scale>                        pixels per dp, when the phone's display size changes; main.c's
 *   sound <name>, mute <0|1>               handled by sound.c, not here
 *   dump                                   logs where every fan card is on screen, for tests
 * A card is <suit>-<rank>, such as hearts-10. Anything malformed is logged and ignored. */

#include <stdbool.h>

#include "anim/anim.h"
#include "core/nm_math.h"

#define TABLE_DECK 32
#define TABLE_BACK 32      /* the atlas cell after the deck */
#define TABLE_MAX_HAND 8
#define TABLE_MAX_TRICK 4
#define TABLE_NAME 32
/* A card at scale 1, in the table's units. */
#define CARD_W 0.6f
#define CARD_H 0.9f

typedef enum { CARD_NONE, CARD_DEALING, CARD_HAND, CARD_TRICK, CARD_COLLECT } TableCardState;

typedef struct {
    TableCardState state;
    int seat;              /* who played it */
    bool armed;            /* first tap of a two-step touch play: raised and waiting for the second */
    AnimTween x, y, z, rx, rz, scale, glow;
    double show_at;        /* a dealt card appears then */
    double gone_at;        /* a collected card disappears then */
    double flight_start, flight_end;  /* a played card's arc, and its small bounce after flight_end */
} TableCard;

typedef struct {
    float x, y;
} TablePoint;

/* One step of a face-down card in the dealer's shuffle and deal. Times are seconds from the show's start. */
typedef struct {
    float start, end;
    vec3 from, to;
    float arc, from_yaw, to_yaw, from_scale, to_scale;
    bool vanish;           /* dealt: it leaves the table when it lands */
} TableBackMove;

#define TABLE_BACK_MOVES 12

/* The dealer's cards carry no identity: they're all backs, and the server alone knows the order. */
typedef struct {
    vec3 rest;             /* where it lies before its first move */
    float yaw, scale;
    int move_count;
    TableBackMove moves[TABLE_BACK_MOVES];
} TableBack;

/* The web client's responsive layout, in CSS pixels (TableLayout.ts). */
typedef struct {
    TablePoint seats[4];   /* seats[0] is unused: our identity is the hand */
    TablePoint played[4];
    TablePoint hand_center;
    float hand_width_scale, hand_card_scale, table_card_scale;
    float marker;          /* the width of a seat's ring; the partner's card lies just under theirs */
    float shadow_y;        /* the height the cards' shadows fall at */
    float raised_top;      /* the highest a raised card of the hand reaches; only once fitted */
} TableLayout;

typedef void TableEventFn(void *user, const char *line);

/* What the last tap did, for diagnostics: a phone whose touches miss the cards shows here. */
typedef enum { TABLE_TAP_FELT, TABLE_TAP_LOWERED, TABLE_TAP_UNPLAYABLE, TABLE_TAP_RAISED, TABLE_TAP_PLAYED } TableTapResult;

typedef struct {
    double at;             /* the table's clock */
    float x, y;            /* in view pixels */
    TableTapResult result;
    int card;              /* the hand card it hit, or -1 */
    float fan[4];          /* the hand on screen when it landed: left, top, right, bottom; zeros when empty */
} TableTap;

typedef struct {
    TableCard cards[TABLE_DECK];
    int hand[TABLE_MAX_HAND];
    int hand_count;
    int trick[TABLE_MAX_TRICK];
    int trick_count;
    bool legal[TABLE_DECK];
    char names[4][TABLE_NAME];
    int active;

    int travel_ms, reveal_ms, collect_ms, stagger_ms;
    bool still;            /* reduced motion */
    double now;
    int pending_winner;    /* of the trick being shown; collected when reveal_at passes */
    double reveal_at;

    TableBack backs[TABLE_DECK];
    int back_stack[TABLE_DECK];  /* the dealer's deck, bottom first; 16 set aside between the rounds */
    int back_stack_count;
    int dealer;
    float deck_inward;     /* how far in from the dealer's lane the deck lies, chosen per deal */
    float deck_fit;        /* the deck's size, from 1 down, where the full size crowds a seat: chosen per deal */
    double backs_at, backs_until;  /* the show runs between these; nothing is drawn outside them */

    float css_w, css_h;    /* the view in CSS pixels */
    float top, side;       /* and what is kept free at the top of it, and on the left and right */
    float view_w, view_h;  /* in real ones */
    TableLayout layout;
    vec3 camera;
    float fov;             /* radians */
    mat4 view_proj;
    vec3 hand_center;
    vec3 played[4];

    TableTap last_tap;
    unsigned taps;         /* counts them, so a reader can tell a new one */

    int drag_card;         /* legal hand card grabbed by a pointer, or -1 */
    int drag_pointer;      /* pointer id holding drag_card */
    float drag_x0, drag_y0;/* down position in view pixels */
    bool dragging;         /* moved past slop and lifting drag_card */

    TableEventFn *on_play;       /* "<suit>-<rank>" when a play is committed */
    TableEventFn *on_unplayable; /* "<suit>-<rank>" when an illegal card is tapped */
    TableEventFn *on_raise;      /* "<suit>-<rank>" when a touch tap raises a legal card */
    TableEventFn *on_log;        /* test output */
    void *user;
} Table;

void table_init(Table *t);
/* The layout from the window's size alone, before the trick is fitted to what's on screen. */
TableLayout table_layout(float width, float height);
/* What the table really uses: table_layout with the trick laid out between the partner's ring and the top of
 * a full fan (GameState.ts's layTrick), which moves the side seats too. Kotlin draws the seats from this. `top` and
 * `side` are what the cutout takes, as in the command. */
TableLayout table_fitted_layout(float width, float height, float top, float side);
/* Where a resting fan of `count` cards lies in a view this size: left, top, right and bottom of each, in the same
 * units as the view, in the fan's order. A later card covers the right of the one before it. Returns how many. A
 * screen reader finds the cards here. */
int table_fan_bounds(float width, float height, int count, float out[][4]);
/* Sets the view, in pixels; density is pixels per CSS pixel. Cards go to their new places at once. */
void table_resize(Table *t, float view_w, float view_h, float density);
void table_command(Table *t, const char *line);
void table_update(Table *t, double now);
/* Something on the table is still moving, so the next frame would differ from the last. */
bool table_busy(const Table *t, double now);
/* touch: a finger asks for two steps, raising the card first, so a stray tap can't play it. */
void table_tap(Table *t, float x, float y, bool touch);
/* Drag / flick-up-to-play: works alongside two-tap so players who swipe a card upward play it naturally. */
void table_pointer_down(Table *t, int id, float x, float y);
void table_pointer_move(Table *t, int id, float x, float y, float slop_px);
bool table_pointer_up(Table *t, int id, float x, float y);
void table_pointer_cancel(Table *t, int id);

int table_card_index(const char *name);   /* -1 if it isn't a card */
void table_card_name(int index, char out[16]);
/* The atlas cell of a card, or TABLE_BACK. uv is u0, v0, u1, v1. */
void table_atlas_uv(int cell, float uv[4]);
/* The card as it stands now. false when it isn't on the table. */
typedef struct {
    vec3 position;
    float rx, rz, scale, glow;
} TablePose;
bool table_pose(const Table *t, int card, TablePose *pose);
/* One of the dealer's face-down cards, i in 0..TABLE_DECK-1. false when it isn't on the table. */
bool table_back_pose(const Table *t, int i, TablePose *pose);
/* The dealer's seat for a first bidder: play runs counter-clockwise and the player on the dealer's right
 * speaks first. */
int table_dealer_seat(int first_bidder);
mat4 table_card_matrix(const Table *t, const TablePose *pose, float width, float height);

/* A card's shadow on the table, for simple_shadow. */
typedef struct {
    mat4 clip;
    float half_w, half_h;
} TableShadow;

/* Cast along the web's directional light. `covering` is the card lying over this one's right side, or NULL;
 * the shadow stops where that card's begins. A card `in_fan` keeps upright sides so its neighbours' shadows
 * meet. `softness` is the blur simple_shadow will be given. */
TableShadow table_card_shadow(const Table *t, const TablePose *pose, const TablePose *covering, bool in_fan, float softness);
/* Where a card's corners are on screen, in view pixels, in order around it. */
void table_card_corners(const Table *t, const TablePose *pose, TablePoint out[4]);
TablePoint table_project(const Table *t, vec3 world);
