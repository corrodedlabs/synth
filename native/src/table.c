#include "table.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "core/log.h"

static const char *const SUITS[4] = {"hearts", "diamonds", "clubs", "spades"};
static const char *const RANKS[8] = {"J", "9", "A", "10", "K", "Q", "8", "7"};

#define CARD_W 0.6f
#define CARD_H 0.9f
#define PLANE_Y 0.2f       /* the trick's height */
#define HAND_Y 0.3f
#define LEGAL_LIFT 0.07f   /* the cards you can play stand a little proud of the fan */
#define RAISED_LIFT 0.22f  /* and the one a first tap raised stands higher */
#define FLIGHT_ARC 0.32f   /* how high a played card rises on its way to the table */
#define LAND_SECONDS 0.16f
#define LAND_SQUASH 0.05f

static float clampf(float v, float lo, float hi)
{
    return v < lo ? lo : v > hi ? hi : v;
}

int table_card_index(const char *name)
{
    for (int s = 0; s < 4; s++) {
        size_t len = strlen(SUITS[s]);
        if (strncmp(name, SUITS[s], len) == 0 && name[len] == '-') {
            for (int r = 0; r < 8; r++)
                if (strcmp(name + len + 1, RANKS[r]) == 0)
                    return s * 8 + r;
        }
    }
    return -1;
}

void table_card_name(int index, char out[16])
{
    snprintf(out, 16, "%s-%s", SUITS[index / 8], RANKS[index % 8]);
}

#define HUD_BAND 64.0f     /* the score along the top, with some air */
#define SCORE_ENDS 59.0f   /* and where its last line does */
#define SCORE_CLEAR 12.0f  /* between that and the partner's ring */
#define PARTNER_RING 66.0f /* as PlayOverlay.kt draws it upright */
#define SEAT_HALF 35.0f    /* a side seat's ring, or a short name below it, to either side of its centre */
#define REVEAL_BAND 60.0f  /* Reveal trump, just above a raised card: 44 high, with 8 above and below */

/* bake-atlas.mjs writes the same grid: six across, with a gutter so mips don't pick up a neighbour. */
void table_atlas_uv(int cell, float uv[4])
{
    const float cols = 6, rows = 6, pad_u = 4.0f / 208, pad_v = 4.0f / 308;
    int col = cell % 6, row = cell / 6;
    uv[0] = (col + pad_u) / cols;
    uv[1] = (row + pad_v) / rows;
    uv[2] = (col + 1 - pad_u) / cols;
    uv[3] = (row + 1 - pad_v) / rows;
}

TableLayout table_layout(float width, float height)
{
    bool short_landscape = height <= 550 && width > height;
    bool compact = width <= 700;
    TableLayout l;
    if (short_landscape) {
        float marker = compact ? 60 : 64, side_x = marker / 2 + 18, top_y = clampf(height * 0.2f, 72, 88);
        float side_y = height * 0.52f;
        /* One trick in the middle of the table, and not a card beside each player far apart. */
        float reach = clampf(width * 0.09f, 62, 80);
        l = (TableLayout){
            .seats = {{0, 0}, {width - side_x, side_y}, {width / 2, top_y}, {side_x, side_y}},
            .played = {{width / 2, height * 0.633f}, {width / 2 + reach, side_y}, {width / 2, top_y + 105}, {width / 2 - reach, side_y}},
            .hand_center = {width / 2, height * 0.825f},
            .hand_width_scale = clampf(width / 1100, 0.58f, 0.78f),
            .hand_card_scale = 0.68f,
            .table_card_scale = 0.95f,
            .marker = marker,
        };
    } else if (compact) {
        float marker = 66, side_x = marker / 2 + 19, top_y = clampf(height * 0.16f, 118, 150);
        float top_card_y = top_y + 112;
        float side_y = clampf(height * 0.43f, top_y + 155, height * 0.48f);
        float inset = side_x + marker / 2 + (width * 0.07f > 40 ? width * 0.07f : 40);
        float bottom_y = side_y + clampf(height * 0.11f, 75, 102);
        /* The camera comes closer as a window squares up, so the cards would take more of it. They give that back. */
        float squaring = clampf(0.65f * height / width, 0.7f, 1);
        l = (TableLayout){
            .seats = {{0, 0}, {width - side_x, side_y}, {width / 2, top_y}, {side_x, side_y}},
            .played = {{width / 2, bottom_y}, {width - inset, side_y}, {width / 2, top_card_y}, {inset, side_y}},
            .hand_center = {width / 2, height * 0.78f},
            .hand_width_scale = clampf(width / 500, 0.7f, 0.84f) * squaring,
            .hand_card_scale = (width <= 375 ? 1.08f : 1.12f) * squaring,
            .table_card_scale = 1.08f * squaring,
            .marker = marker,
        };
    } else {
        float marker = 88, side_x = clampf(width * 0.12f, 100, 220), top_y = clampf(height * 0.14f, 112, 138);
        float top_card_y = top_y + 168;
        bool is_short = height < 700;
        float tall_side = height * 0.46f > top_card_y + 70 ? height * 0.46f : top_card_y + 70;
        float side_y = is_short ? top_card_y + 58 : tall_side;
        /* The cards grow with the window and the seats' names don't, so the lanes keep clear of a long name. */
        float inset = side_x + marker / 2 + (height * 0.075f > 63 ? height * 0.075f : 63);
        float hand_y = height - (is_short ? (height * 0.165f > 105 ? height * 0.165f : 105) : clampf(height * 0.18f, 110, 165));
        float bottom_y = is_short ? side_y + 36 : side_y + clampf(height * 0.11f, 68, 105);
        l = (TableLayout){
            .seats = {{0, 0}, {width - side_x, side_y}, {width / 2, top_y}, {side_x, side_y}},
            .played = {{width / 2, bottom_y}, {width - inset, side_y}, {width / 2, top_card_y}, {inset, side_y}},
            .hand_center = {width / 2, hand_y},
            .hand_width_scale = clampf(width / 1024, 0.8f, 1),
            .hand_card_scale = is_short ? 0.86f : 1,
            .table_card_scale = is_short ? 0.76f : 0.95f,
            .marker = marker,
        };
    }
    /* The cards of a short window are small, and shadows as far below them as elsewhere would lie beside them. */
    l.shadow_y = height <= 550 ? -0.25f : -0.4f;
    return l;
}

/* The camera matches SceneManager.ts. Clip y runs down in Vulkan, and there's no depth buffer, so z only
 * has to stay inside the clip volume. */
static void update_camera(Table *t)
{
    float aspect = t->css_w / t->css_h;
    if (aspect < 1) {
        float portrait = clampf(1 / aspect, 1, 2.2f);
        float deg = 38 * portrait < 70 ? 38 * portrait : 70;
        t->fov = deg * NM_PI / 180;
        t->camera = v3(0, 5.9f + 0.8f * (portrait - 1), 6.4f + 1.6f * (portrait - 1));
    } else {
        t->fov = 38 * NM_PI / 180;
        t->camera = v3(0, 5.9f, 6.4f);
    }
    vec3 f = v3_norm(v3_sub(v3(0, 0.15f, 0.1f), t->camera));
    vec3 r = v3_norm(v3_cross(f, v3(0, 1, 0)));
    vec3 u = v3_cross(r, f);
    float tn = 1 / tanf(t->fov / 2);
    vec3 e = t->camera;
    /* Rows: x, y, z, w of clip space. */
    float row_x[4] = {r.x * tn / aspect, r.y * tn / aspect, r.z * tn / aspect, -v3_dot(r, e) * tn / aspect};
    float row_y[4] = {-u.x * tn, -u.y * tn, -u.z * tn, v3_dot(u, e) * tn};
    float row_w[4] = {f.x, f.y, f.z, -v3_dot(f, e)};
    for (int c = 0; c < 4; c++) {
        t->view_proj.m[c * 4] = row_x[c];
        t->view_proj.m[c * 4 + 1] = row_y[c];
        t->view_proj.m[c * 4 + 2] = row_w[c] * 0.5f;
        t->view_proj.m[c * 4 + 3] = row_w[c];
    }
}

/* TableLayout.ts's screenPointOnPlane: the world point on a height that lands on this CSS pixel. */
static vec3 screen_on_plane(const Table *t, TablePoint p, float plane_y)
{
    vec3 f = v3_norm(v3_sub(v3(0, 0.15f, 0.1f), t->camera));
    vec3 r = v3_norm(v3_cross(f, v3(0, 1, 0)));
    vec3 u = v3_cross(r, f);
    float aspect = t->css_w / t->css_h, half = tanf(t->fov / 2);
    float nx = p.x / t->css_w * 2 - 1, ny = 1 - p.y / t->css_h * 2;
    vec3 dir = v3_norm(v3_add(f, v3_add(v3_scale(r, nx * half * aspect), v3_scale(u, ny * half))));
    float dist = (plane_y - t->camera.y) / dir.y;
    return v3_add(t->camera, v3_scale(dir, dist));
}

static float face_camera_rx(const Table *t, vec3 p)
{
    vec3 to = v3_sub(t->camera, p);
    return -atan2f(to.y, to.z);
}

/* Hand.ts's fan: a gentle arc whose spacing adapts to the hand's size. */
static void fan_slot(const Table *t, int index, int count, vec3 *pos, float *rx, float *rz)
{
    float width = t->layout.hand_width_scale;
    float step = 0.53f * width, limit = 2.4f * width;
    float spread = step * (count - 1) / 2 < limit ? step * (count - 1) / 2 : limit;
    float y0 = t->hand_center.y, y1 = y0 + 0.4f;
    float a = count > 1 ? (float)index / (count - 1) : 0.5f, b = 1 - a;
    pos->x = t->hand_center.x + (b * b * -spread + a * a * spread);
    pos->y = b * b * y0 + 2 * b * a * y1 + a * a * y0;
    pos->z = t->hand_center.z + index * 0.012f;
    *rx = face_camera_rx(t, *pos);
    *rz = -(a - 0.5f) * 2 * 0.16f;
}

static void move_card(TableCard *c, vec3 p, float rx, float rz, float scale, double now, float delay, float seconds)
{
    anim_to(&c->x, p.x, now, delay, seconds, ANIM_QUAD_OUT);
    anim_to(&c->y, p.y, now, delay, seconds, ANIM_QUAD_OUT);
    anim_to(&c->z, p.z, now, delay, seconds, ANIM_QUAD_OUT);
    anim_to(&c->rx, rx, now, delay, seconds, ANIM_QUAD_OUT);
    anim_to(&c->rz, rz, now, delay, seconds, ANIM_QUAD_OUT);
    anim_to(&c->scale, scale, now, delay, seconds, ANIM_QUAD_OUT);
}

static void arrange_hand(Table *t, float seconds)
{
    if (t->still)
        seconds = 0;
    for (int i = 0; i < t->hand_count; i++) {
        if (t->dragging && t->hand[i] == t->drag_card)
            continue;
        vec3 p;
        float rx, rz;
        fan_slot(t, i, t->hand_count, &p, &rx, &rz);
        TableCard *c = &t->cards[t->hand[i]];
        if (c->armed)
            p.y += RAISED_LIFT;
        else if (t->legal[t->hand[i]])
            p.y += LEGAL_LIFT;
        if (c->state == CARD_DEALING) {
            /* It holds below the fan until its moment, then slides in. */
            float delay = (float)(c->show_at - t->now);
            move_card(c, p, rx, rz, t->layout.hand_card_scale, t->now, delay > 0 ? delay : 0, t->still ? 0 : 0.4f);
        } else {
            move_card(c, p, rx, rz, t->layout.hand_card_scale, t->now, 0, seconds);
        }
    }
}

static const float TILTS[4] = {0.05f, -0.07f, 0.04f, 0.08f};

static void place_trick_card(Table *t, int card, int stack, bool immediate)
{
    TableCard *c = &t->cards[card];
    vec3 p = t->played[c->seat];
    float rx = face_camera_rx(t, p);
    p.y += (stack + 1) * 0.005f;
    float seconds = immediate || t->still ? 0 : t->travel_ms / 1000.0f;
    move_card(c, p, rx, TILTS[c->seat], t->layout.table_card_scale, t->now, 0, seconds);
    c->flight_start = t->now;
    c->flight_end = t->now + seconds;
}

/* The top and bottom on screen, in CSS pixels, of a card lying as `pose`. */
static void pose_span(const Table *t, const TablePose *pose, float *top, float *bottom)
{
    TablePoint q[4];
    table_card_corners(t, pose, q);
    float density = t->view_w / t->css_w;
    *top = 1e9f;
    *bottom = -1e9f;
    for (int i = 0; i < 4; i++) {
        *top = q[i].y / density < *top ? q[i].y / density : *top;
        *bottom = q[i].y / density > *bottom ? q[i].y / density : *bottom;
    }
}

/* Half a trick card's height on screen, lying in its seat's lane. */
static float lane_half(const Table *t, int seat)
{
    vec3 p = screen_on_plane(t, t->layout.played[seat], PLANE_Y);
    TablePose pose = {.position = p, .rx = face_camera_rx(t, p), .rz = TILTS[seat], .scale = t->layout.table_card_scale};
    float top, bottom;
    pose_span(t, &pose, &top, &bottom);
    return (bottom - top) / 2;
}

/* Hand.ts's fanScreenExtent(8).top: the highest a full fan reaches, each card raised as on a hover. */
static float fan_top(const Table *t)
{
    float best = 1e9f;
    for (int i = 0; i < TABLE_MAX_HAND; i++) {
        TablePose pose = {.scale = t->layout.hand_card_scale};
        fan_slot(t, i, TABLE_MAX_HAND, &pose.position, &pose.rx, &pose.rz);
        float lift = 0.12f * pose.scale;
        pose.position = v3_add(pose.position, v3(0, cosf(pose.rx) * lift, sinf(pose.rx) * lift));
        float top, bottom;
        pose_span(t, &pose, &top, &bottom);
        best = top < best ? top : best;
    }
    return best;
}

/* The highest a card of ours gets when it's raised, however many are left. */
static float raised_top(const Table *t)
{
    float best = 1e9f;
    for (int count = 1; count <= TABLE_MAX_HAND; count++) {
        for (int i = 0; i < count; i++) {
            TablePose pose = {.scale = t->layout.hand_card_scale};
            fan_slot(t, i, count, &pose.position, &pose.rx, &pose.rz);
            pose.position.y += RAISED_LIFT;
            float top, bottom;
            pose_span(t, &pose, &top, &bottom);
            best = top < best ? top : best;
        }
    }
    return best;
}

/* GameState.ts's layTrick: the trick is a cross between the partner and our fan, laid out from what is on
 * screen. The partner's card lies just under their ring, ours just above the fan, and the side seats sit
 * with their cards level with the middle of the two. So each card lies in front of whoever threw it, and the
 * partner's never sits down by ours. The side seats go up as far as Reveal trump needs. Two things differ from the
 * website on purpose: that limit holds in every window here, since PlayOverlay.kt always puts the button just above
 * the hand and the website only does in a short one, and clear_cutout has already moved the seats at every size.
 * Needs the camera and the hand's centre. */
static void fit_trick(Table *t)
{
    TableLayout base = t->layout;
    float fan = fan_top(t);
    base.raised_top = raised_top(t);
    /* A card's size on screen depends on where it lies, so settle it twice. */
    for (int pass = 0; pass < 2; pass++) {
        float top_half = lane_half(t, 2), our_half = lane_half(t, 0), side_half = lane_half(t, 1);
        float top_y = base.seats[2].y + base.marker / 2 + (top_half * 0.3f > 10 ? top_half * 0.3f : 10) + top_half;
        float ours = fan - (our_half * 0.3f > 12 ? our_half * 0.3f : 12) - our_half;
        float bottom_y = base.played[0].y < ours ? base.played[0].y : ours;
        float side_y = fminf((top_y + bottom_y) / 2, base.raised_top - REVEAL_BAND - side_half);
        t->layout = base;
        t->layout.seats[1].y = t->layout.seats[3].y = side_y;
        t->layout.played[1].y = t->layout.played[3].y = side_y;
        t->layout.played[2].y = top_y;
        t->layout.played[0].y = bottom_y;
    }
}

/* What the camera's cutout takes. Upright, the score is centred above the partner, and a cutout above the score
 * pushes it down. They move down too when it would come near them, and fit_trick makes the rest follow. On a phone
 * on its side, both side seats move in from the cutout, so that the table is the same on the left and the right. */
static void clear_cutout(TableLayout *l, float width, float height, float top, float side)
{
    float lowest = top + SCORE_ENDS + SCORE_CLEAR + PARTNER_RING / 2;
    if (width <= height && l->seats[2].y < lowest)
        l->seats[2].y = lowest;
    l->seats[3].x = fmaxf(l->seats[3].x, side + SEAT_HALF);
    l->seats[1].x = width - l->seats[3].x;
}

/* A bare table for asking where things go in a view this size, in CSS pixels. free() it. */
static Table *measuring_table(float width, float height)
{
    Table *t = calloc(1, sizeof *t);
    if (!t)
        return NULL;
    t->view_w = t->css_w = width;
    t->view_h = t->css_h = height;
    t->layout = table_layout(width, height);
    update_camera(t);
    t->hand_center = screen_on_plane(t, t->layout.hand_center, HAND_Y);
    return t;
}

TableLayout table_fitted_layout(float width, float height, float top, float side)
{
    Table *t = measuring_table(width, height);
    if (!t)
        return table_layout(width, height);
    clear_cutout(&t->layout, width, height, top, side);
    fit_trick(t);
    TableLayout l = t->layout;
    free(t);
    return l;
}

int table_fan_bounds(float width, float height, int count, float out[][4])
{
    Table *t = count > 0 && count <= TABLE_MAX_HAND ? measuring_table(width, height) : NULL;
    if (!t)
        return 0;
    for (int i = 0; i < count; i++) {
        TablePose pose = {.scale = t->layout.hand_card_scale};
        fan_slot(t, i, count, &pose.position, &pose.rx, &pose.rz);
        TablePoint q[4];
        table_card_corners(t, &pose, q);
        float *b = out[i];
        b[0] = b[2] = q[0].x;
        b[1] = b[3] = q[0].y;
        for (int k = 1; k < 4; k++) {
            b[0] = fminf(b[0], q[k].x);
            b[1] = fminf(b[1], q[k].y);
            b[2] = fmaxf(b[2], q[k].x);
            b[3] = fmaxf(b[3], q[k].y);
        }
    }
    free(t);
    return count;
}

static void relayout(Table *t)
{
    t->layout = table_layout(t->css_w, t->css_h);
    update_camera(t);
    vec3 hc = screen_on_plane(t, t->layout.hand_center, HAND_Y);
    t->hand_center = hc;
    clear_cutout(&t->layout, t->css_w, t->css_h, t->top, t->side);
    fit_trick(t);
    for (int i = 0; i < 4; i++)
        t->played[i] = screen_on_plane(t, t->layout.played[i], PLANE_Y);
    arrange_hand(t, 0);
    for (int i = 0; i < t->trick_count; i++)
        place_trick_card(t, t->trick[i], i, true);
}

void table_init(Table *t)
{
    memset(t, 0, sizeof *t);
    t->travel_ms = 560;
    t->reveal_ms = 620;
    t->collect_ms = 650;
    t->stagger_ms = 82;
    t->active = -1;
    t->pending_winner = -1;
    t->drag_card = -1;
    t->dragging = false;
    table_resize(t, 1080, 2340, 3);
}

void table_resize(Table *t, float view_w, float view_h, float density)
{
    t->view_w = view_w;
    t->view_h = view_h;
    t->css_w = view_w / density;
    t->css_h = view_h / density;
    relayout(t);
}

static void remove_from_hand(Table *t, int card)
{
    if (card == t->drag_card) {
        t->drag_card = -1;
        t->dragging = false;
    }
    for (int i = 0; i < t->hand_count; i++) {
        if (t->hand[i] == card) {
            memmove(&t->hand[i], &t->hand[i + 1], (size_t)(t->hand_count - i - 1) * sizeof *t->hand);
            t->hand_count--;
            return;
        }
    }
}

static void reset_table(Table *t)
{
    for (int i = 0; i < TABLE_DECK; i++) {
        t->cards[i].state = CARD_NONE;
        t->cards[i].armed = false;
        t->legal[i] = false;
    }
    t->hand_count = t->trick_count = 0;
    t->active = -1;
    t->drag_card = -1;
    t->dragging = false;
    t->pending_winner = -1;
}

static void add_to_hand(Table *t, int card, double show_at)
{
    if (t->hand_count == TABLE_MAX_HAND || t->cards[card].state == CARD_HAND || t->cards[card].state == CARD_DEALING)
        return;
    TableCard *c = &t->cards[card];
    *c = (TableCard){.state = show_at > t->now ? CARD_DEALING : CARD_HAND, .show_at = show_at};
    /* It starts just below the fan, already facing the camera. */
    vec3 spawn = v3_add(t->hand_center, v3(0, -0.5f, 0.5f));
    anim_set(&c->x, spawn.x);
    anim_set(&c->y, spawn.y);
    anim_set(&c->z, spawn.z);
    anim_set(&c->rx, face_camera_rx(t, spawn));
    anim_set(&c->rz, 0);
    anim_set(&c->scale, t->layout.hand_card_scale);
    anim_set(&c->glow, 0);
    t->hand[t->hand_count++] = card;
}

/* The winner gathers the trick onto their own card, and it sinks there. Swept off toward their seat,
   it ran over the names and the outcome on its way. */
static void start_collect(Table *t, int winner)
{
    vec3 target = t->played[winner];
    target.y += 0.02f;
    for (int i = 0; i < t->trick_count; i++) {
        TableCard *c = &t->cards[t->trick[i]];
        c->state = CARD_COLLECT;
        c->gone_at = t->now + t->collect_ms / 1000.0;
        anim_to(&c->glow, 0, t->now, 0, 0.12f, ANIM_QUAD_OUT);
        float seconds = t->collect_ms / 1000.0f;
        anim_to(&c->x, target.x, t->now, 0, seconds * 0.6f, ANIM_QUAD_OUT);
        anim_to(&c->y, target.y, t->now, 0, seconds * 0.6f, ANIM_QUAD_OUT);
        anim_to(&c->z, target.z, t->now, 0, seconds * 0.6f, ANIM_QUAD_OUT);
        anim_to(&c->scale, t->layout.table_card_scale * 0.1f, t->now, 0, seconds, ANIM_QUAD_OUT);
    }
    t->trick_count = 0;
}

static void cmd_play(Table *t, int seat, int card, bool immediate)
{
    if (t->pending_winner >= 0) {
        /* The last trick is still on show, as when plays queued up while the app was away. It goes now, so
         * this card has somewhere to land. */
        start_collect(t, t->pending_winner);
        t->pending_winner = -1;
    }
    if (t->trick_count == TABLE_MAX_TRICK)
        return;  /* the last trick's cards were never cleared: a snapshot will put this right */
    TableCard *c = &t->cards[card];
    bool from_hand = c->state == CARD_HAND || c->state == CARD_DEALING;
    if (from_hand) {
        remove_from_hand(t, card);
        c->armed = false;
    } else {
        /* Someone else's card comes in from their side. It appears most of the way from their ring to
           its place, so it never crosses their name. */
        *c = (TableCard){0};
        vec3 start = t->hand_center;
        if (seat != 0) {
            vec3 ring = screen_on_plane(t, t->layout.seats[seat], PLANE_Y);
            start = v3_add(ring, v3_scale(v3_sub(t->played[seat], ring), 0.8f));
        }
        anim_set(&c->x, start.x);
        anim_set(&c->y, start.y);
        anim_set(&c->z, start.z);
        anim_set(&c->rx, face_camera_rx(t, start));
        anim_set(&c->rz, 0);
        anim_set(&c->scale, t->layout.table_card_scale * 0.8f);
        anim_set(&c->glow, 0);
    }
    c->state = CARD_TRICK;
    c->seat = seat;
    t->trick[t->trick_count++] = card;
    place_trick_card(t, card, t->trick_count - 1, immediate);
    if (from_hand)
        arrange_hand(t, 0.4f);
}

/* ---- The dealer's shuffle and deal, as the web's DealerDeck.ts shows them ---- */

#define BACK_THICK 0.006f
#define DECK_SCALE 1.45f  /* the deck is the one thing on the table while it's shuffled */
#define HELD 0.07f         /* how far off the table the dealer holds the deck */
#define HOP 0.13f          /* how high a packet hops */
#define KEEP_CLEAR 6.0f

int table_dealer_seat(int first_bidder)
{
    return ((first_bidder % 4) + 3) % 4;
}

static float deck_scale(const Table *t)
{
    return t->layout.table_card_scale * DECK_SCALE * (t->deck_fit > 0 ? t->deck_fit : 1);
}

static float jitter(void)
{
    return ((float)rand() / (float)RAND_MAX - 0.5f) * 0.08f;
}

/* In front of the dealer: their trick lane, drawn `inward` towards the middle of the table, then nudged to one
 * side (-1) or the other (+1) for the shuffle's two piles, which sit side by side across the screen. */
static vec3 deck_anchor(const Table *t, int seat, int side, float inward)
{
    TablePoint centre = {0, 0};
    for (int i = 0; i < 4; i++) {
        centre.x += t->layout.played[i].x / 4;
        centre.y += t->layout.played[i].y / 4;
    }
    TablePoint lane = t->layout.played[seat];
    TablePoint spot = {lane.x + (centre.x - lane.x) * inward, lane.y + (centre.y - lane.y) * inward};
    vec3 w = screen_on_plane(t, spot, PLANE_Y);
    w.x += (float)side * 0.4f * deck_scale(t);
    return w;
}

/* What the cards keep off, in CSS pixels: the screen's edges, the score's band and each seat's ring and
 * name. A side seat's name is below its ring (the web's seat label is at most 120 wide). The partner's is
 * right of theirs, and their call or turn word left of it, so theirs is a band level with the ring. */
static bool rect_clear(const Table *t, float l, float top, float r, float b)
{
    if (l < 0 || top < t->top + HUD_BAND || r > t->css_w || b > t->css_h)
        return false;
    for (int seat = 1; seat < 4; seat++) {
        TablePoint s = t->layout.seats[seat];
        float ring = t->layout.marker / 2;
        bool hit = seat == 2 ? l < s.x + ring + 150 && r > s.x - ring - 90 && top < s.y + ring + 4 && b > s.y - ring - 4
                             : l < s.x + 62 && r > s.x - 62 && top < s.y + 60 && b > s.y - 48;
        if (hit)
            return false;
    }
    return true;
}

static bool footprint_clear(const Table *t, const vec3 *points, int n, float half_x, float half_z)
{
    float density = t->view_w / t->css_w;
    float l = 1e9f, top = 1e9f, r = -1e9f, b = -1e9f;
    for (int i = 0; i < n; i++) {
        for (int sx = -1; sx <= 1; sx += 2) {
            for (int sz = -1; sz <= 1; sz += 2) {
                TablePoint q = table_project(t, v3_add(points[i], v3((float)sx * half_x, 0, (float)sz * half_z)));
                q.x /= density;
                q.y /= density;
                l = q.x < l ? q.x : l;
                r = q.x > r ? q.x : r;
                top = q.y < top ? q.y : top;
                b = q.y > b ? q.y : b;
            }
        }
    }
    return rect_clear(t, l - KEEP_CLEAR, top - KEEP_CLEAR, r + KEEP_CLEAR, b + KEEP_CLEAR);
}

/* The least step in from the lane that keeps the whole shuffle off every seat and the score. */
/* The least step in from the lane, at the largest size, that keeps the whole shuffle off every seat and the
 * score. A narrow phone has too little room between the side seats for the full-size deck: it shrinks a little
 * there, and only there. Sets the deck's size as it goes. */
static float choose_inward(Table *t, int seat)
{
    /* nearest the open middle of the table, leaning a little towards the dealer */
    static const float steps[] = {0.8f, 0.65f, 0.5f, 0.35f, 0.2f};
    static const float fits[] = {1, 0.9f, 0.8f, 0.7f};
    for (size_t f = 0; f < sizeof fits / sizeof *fits; f++) {
        t->deck_fit = fits[f];
        float half = deck_scale(t) * 0.5f * 1.15f;
        for (size_t i = 0; i < sizeof steps / sizeof *steps; i++) {
            vec3 p[4] = {deck_anchor(t, seat, -1, steps[i]), deck_anchor(t, seat, 0, steps[i]), deck_anchor(t, seat, 1, steps[i])};
            /* the dealer's hand, with the whole deck stacked in it */
            p[3] = v3_add(p[0], v3(0, HELD + TABLE_DECK * BACK_THICK, 0));
            if (footprint_clear(t, p, 4, half * CARD_W, half * CARD_H))
                return steps[i];
        }
    }
    return steps[sizeof steps / sizeof *steps - 1];
}

/* Where a packet lands: ours at the hand, an opponent's towards their seat, short of their name. */
static vec3 packet_target(const Table *t, int seat)
{
    static const float ours[] = {0, 0.25f, 0.5f, 0.75f, 1};
    static const float theirs[] = {0.5f, 0.35f, 0.2f, 0, -0.15f, -0.3f};
    TablePoint from = seat == 0 ? t->layout.hand_center : t->layout.played[seat];
    TablePoint to = seat == 0 ? t->layout.played[0] : t->layout.seats[seat];
    const float *reach = seat == 0 ? ours : theirs;
    int count = seat == 0 ? 5 : 6;
    float plane = seat == 0 ? HAND_Y : PLANE_Y;
    float size = deck_scale(t) * (seat == 0 ? 1.1f : 0.45f) * 1.15f;
    /* packets to the side seats turn a quarter on the way */
    float half_x = (seat % 2 ? CARD_H : CARD_W) * 0.5f * size, half_z = (seat % 2 ? CARD_W : CARD_H) * 0.5f * size;
    vec3 w = v3(0, 0, 0);
    for (int i = 0; i < count; i++) {
        TablePoint p = {from.x + (to.x - from.x) * reach[i], from.y + (to.y - from.y) * reach[i]};
        w = screen_on_plane(t, p, plane);
        /* the end of the flight still carries some of its arc */
        vec3 pts[2] = {w, v3_add(w, v3(0, 0.3f, 0))};
        if (footprint_clear(t, pts, 2, half_x, half_z))
            break;
    }
    return w;
}

static vec3 level(vec3 base, int height)
{
    return v3_add(base, v3(0, (float)(height + 1) * BACK_THICK, 0));
}

static void back_move(Table *t, int i, vec3 to, float start, float end, float arc, float yaw, float scale, bool vanish)
{
    TableBack *b = &t->backs[i];
    if (b->move_count == TABLE_BACK_MOVES)
        return;
    const TableBackMove *last = b->move_count ? &b->moves[b->move_count - 1] : NULL;
    b->moves[b->move_count++] = (TableBackMove){
        .start = start, .end = end,
        .from = last ? last->to : b->rest, .to = to, .arc = arc,
        .from_yaw = last ? last->to_yaw : b->yaw, .to_yaw = yaw,
        .from_scale = last ? last->to_scale : b->scale, .to_scale = scale,
        .vanish = vanish,
    };
}

/* The top four of the deck to each seat in turn, from the first bidder. */
static void plan_round(Table *t, int first, float start, float seconds)
{
    float stretch = seconds / (0.110f * 3 + 0.320f);
    for (int k = 0; k < 4 && t->back_stack_count >= 4; k++) {
        int seat = (first + k) % 4;
        float begin = start + (float)k * 0.110f * stretch, end = begin + 0.320f * stretch;
        vec3 target = packet_target(t, seat);
        for (int h = 0; h < 4; h++) {
            int i = t->back_stack[t->back_stack_count - 4 + h];
            const TableBack *b = &t->backs[i];
            const TableBackMove *last = b->move_count ? &b->moves[b->move_count - 1] : NULL;
            float yaw = (last ? last->to_yaw : b->yaw) + (seat % 2 ? NM_PI / 2 : 0);
            float scale = deck_scale(t) * (seat == 0 ? 1.1f : 0.45f);
            /* the four go out close together, not as one block */
            float lag = (float)(3 - h) * 0.014f * stretch;
            back_move(t, i, level(target, h), begin + lag, end + lag, 0.45f, yaw, scale, true);
        }
        t->back_stack_count -= 4;
    }
}

static void clear_moves(Table *t)
{
    for (int i = 0; i < TABLE_DECK; i++)
        t->backs[i].move_count = 0;
}

/* A pile by hand is never quite square: each card sits a hair off. */
static vec3 messy(vec3 base, int height, float size)
{
    float dx = ((float)rand() / (float)RAND_MAX - 0.5f) * 0.025f * size;
    float dz = ((float)rand() / (float)RAND_MAX - 0.5f) * 0.025f * size;
    return v3_add(level(base, height), v3(dx, 0, dz));
}

/* Gather, two overhand shuffles, a cut, then the first round of packets, as the web's DealerDeck.ts does it.
 * The last hand's tricks gather into one deck and square up; the dealer picks it up just off the table and
 * drops small packets off its top onto the other side, a couple in the air at once, then does it again back
 * the other way; a cut, a tap to square it, and the deal. Each card in a packet leaves a moment after the one
 * under it, so a packet reads as cards and not as a block. */
static void cmd_shuffle(Table *t, int first, float shuffle_s, float round_s)
{
    clear_moves(t);
    t->back_stack_count = 0;
    t->backs_until = 0;
    if (shuffle_s + round_s <= 0)
        return;
    t->dealer = table_dealer_seat(first);
    t->deck_inward = choose_inward(t, t->dealer);
    float scale = deck_scale(t);
    vec3 left = deck_anchor(t, t->dealer, -1, t->deck_inward);
    vec3 middle = deck_anchor(t, t->dealer, 0, t->deck_inward);
    vec3 right = deck_anchor(t, t->dealer, 1, t->deck_inward);
    float clock = 0.140f;
#define SOFT_YAW (jitter() * 0.6f)

    /* The last hand's tricks, one pile per team either side of the dealer. One slides to the middle and the
     * other goes on top of it. */
    for (int i = 0; i < TABLE_DECK; i++) {
        TableBack *b = &t->backs[i];
        b->rest = messy(i < 16 ? left : right, i % 16, scale);
        b->yaw = jitter();
        b->scale = scale;
    }
    for (int i = 0; i < 16; i++)
        back_move(t, i, messy(middle, i, scale), clock, clock + 0.220f, 0, SOFT_YAW, scale, false);
    for (int i = 16; i < TABLE_DECK; i++) {
        float leave = clock + 0.132f + (float)(i - 16) * 0.003f;
        back_move(t, i, messy(middle, i, scale), leave, leave + 0.260f, HOP * 1.4f, SOFT_YAW, scale, false);
    }
    clock += 0.132f + 0.260f + 16 * 0.003f;
    int stack[TABLE_DECK], n = TABLE_DECK;
    for (int i = 0; i < TABLE_DECK; i++) {
        stack[i] = i;
        back_move(t, i, level(middle, i), clock, clock + 0.090f, 0, 0, scale, false);
    }
    clock += 0.090f;

    /* Two overhand shuffles, the second back the way the first came. */
    for (int pass = 0; pass < 2; pass++) {
        vec3 from = pass == 0 ? left : right, to = pass == 0 ? right : left;
        /* the dealer takes the deck up in one hand, just off the table */
        for (int h = 0; h < n; h++)
            back_move(t, stack[h], v3_add(level(from, h), v3(0, HELD, 0)), clock, clock + 0.150f, HOP * 0.5f, 0, scale,
                      false);
        clock += 0.150f;
        int pile[TABLE_DECK], m = 0;
        while (n > 0) {
            int size = 3 + rand() % 4;
            if (size > n)
                size = n;
            /* the packet's bottom card leaves first, the ones above it just after */
            for (int k = 0; k < size; k++) {
                int card = stack[n - size + k];
                float leave = clock + (float)k * 0.009f;
                back_move(t, card, messy(to, m, scale), leave, leave + 0.230f, HOP, SOFT_YAW, scale, false);
                pile[m++] = card;
            }
            n -= size;
            clock += 0.120f;
        }
        clock += 0.230f - 0.120f + 0.009f * 6;
        memcpy(stack, pile, sizeof pile);
        n = m;
    }

    /* The cut: the top half slides to the middle, and the rest goes over onto it. */
    int half = n / 2;
    for (int h = 0; h < n - half; h++)
        back_move(t, stack[half + h], messy(middle, h, scale), clock, clock + 0.240f, 0, SOFT_YAW, scale, false);
    clock += 0.240f * 0.7f;
    for (int h = 0; h < half; h++) {
        float leave = clock + (float)h * 0.002f;
        back_move(t, stack[h], messy(middle, n - half + h, scale), leave, leave + 0.300f, HOP * 1.6f, SOFT_YAW, scale,
                  false);
    }
    clock += 0.300f + (float)half * 0.002f;
    t->back_stack_count = 0;
    for (int h = half; h < n; h++)
        t->back_stack[t->back_stack_count++] = stack[h];
    for (int h = 0; h < half; h++)
        t->back_stack[t->back_stack_count++] = stack[h];
    /* and a tap on the table to square it */
    for (int h = 0; h < t->back_stack_count; h++)
        back_move(t, t->back_stack[h], level(middle, h), clock, clock + 0.090f, 0, 0, scale, false);
    clock += 0.090f;
#undef SOFT_YAW

    /* Fit the nominal shuffle into the time asked for. */
    float stretch = shuffle_s / clock;
    for (int i = 0; i < TABLE_DECK; i++) {
        for (int k = 0; k < t->backs[i].move_count; k++) {
            t->backs[i].moves[k].start *= stretch;
            t->backs[i].moves[k].end *= stretch;
        }
    }
    plan_round(t, first, shuffle_s, round_s);
    t->backs_at = t->now;
    t->backs_until = t->now + shuffle_s + round_s;
}

static void cmd_deal_round(Table *t, int first, float round_s)
{
    clear_moves(t);
    t->backs_until = 0;
    if (round_s <= 0 || t->back_stack_count < 16) {
        nm_log("table: no deck to deal from");
        t->back_stack_count = 0;
        return;
    }
    t->dealer = table_dealer_seat(first);
    t->deck_inward = choose_inward(t, t->dealer);
    vec3 base = deck_anchor(t, t->dealer, 0, t->deck_inward);
    float drop = round_s * 0.18f, scale = deck_scale(t);
    /* The set-aside deck drops back in front of the dealer, then goes round. */
    for (int h = 0; h < t->back_stack_count; h++) {
        TableBack *b = &t->backs[t->back_stack[h]];
        b->rest = v3_add(level(base, h), v3(0, 0.3f, 0));
        b->yaw = jitter();
        b->scale = scale;
        back_move(t, t->back_stack[h], level(base, h), 0, drop, 0, b->yaw, scale, false);
    }
    plan_round(t, first, drop, round_s - drop);
    t->backs_at = t->now;
    t->backs_until = t->now + round_s;
}

bool table_back_pose(const Table *t, int i, TablePose *pose)
{
    if (i < 0 || i >= TABLE_DECK || t->now < t->backs_at || t->now > t->backs_until)
        return false;
    const TableBack *b = &t->backs[i];
    if (b->move_count == 0)
        return false;
    float time = (float)(t->now - t->backs_at);
    vec3 p = b->rest;
    float yaw = b->yaw, scale = b->scale;
    for (int k = 0; k < b->move_count; k++) {
        const TableBackMove *m = &b->moves[k];
        if (time < m->start)
            break;
        float u = m->end > m->start ? (time - m->start) / (m->end - m->start) : 1;
        if (u > 1)
            u = 1;
        if (m->vanish && u >= 1)
            return false;
        float e = u < 0.5f ? 2 * u * u : 1 - (-2 * u + 2) * (-2 * u + 2) / 2;
        p = v3_add(m->from, v3_scale(v3_sub(m->to, m->from), e));
        p.y += m->arc * sinf(NM_PI * u);
        yaw = m->from_yaw + (m->to_yaw - m->from_yaw) * e;
        scale = m->from_scale + (m->to_scale - m->from_scale) * e;
    }
    *pose = (TablePose){.position = p, .rx = -NM_PI / 2, .rz = yaw, .scale = scale, .glow = 0};
    return true;
}

static void log_line(Table *t, const char *line)
{
    if (t->on_log)
        t->on_log(t->user, line);
    else
        nm_log("%s", line);
}

static void dump(Table *t)
{
    char line[128], name[16];
    for (int i = 0; i < t->hand_count; i++) {
        TablePose pose;
        if (!table_pose(t, t->hand[i], &pose))
            continue;
        TablePoint q[4];
        table_card_corners(t, &pose, q);
        table_card_name(t->hand[i], name);
        snprintf(line, sizeof line, "table: card %s %d %.0f %.0f legal=%d armed=%d", name, i,
                 (q[0].x + q[1].x + q[2].x + q[3].x) / 4, (q[0].y + q[1].y + q[2].y + q[3].y) / 4,
                 t->legal[t->hand[i]], t->cards[t->hand[i]].armed);
        log_line(t, line);
    }
    snprintf(line, sizeof line, "table: hand %d trick %d active %d", t->hand_count, t->trick_count, t->active);
    log_line(t, line);
}

void table_command(Table *t, const char *text)
{
    char buffer[512];
    snprintf(buffer, sizeof buffer, "%s", text);
    char *save = NULL;
    char *word = strtok_r(buffer, " ", &save);
    if (!word)
        return;

    if (!strcmp(word, "reset")) {
        reset_table(t);
        /* the show stops; a set-aside deck is kept for its second round */
        t->backs_until = 0;
    } else if (!strcmp(word, "shuffle") || !strcmp(word, "dealround")) {
        bool shuffle = word[0] == 's';
        char *a = strtok_r(NULL, " ", &save), *b = strtok_r(NULL, " ", &save), *c = strtok_r(NULL, " ", &save);
        int first = a ? atoi(a) : -1;
        if (first < 0 || first > 3 || !b || (shuffle && !c))
            nm_log("table: bad command: %s", text);
        else if (shuffle)
            cmd_shuffle(t, first, atoi(b) / 1000.0f, atoi(c) / 1000.0f);
        else
            cmd_deal_round(t, first, atoi(b) / 1000.0f);
    } else if (!strcmp(word, "seats")) {
        const char *rest = text + 6;
        for (int i = 0; i < 4; i++) {
            const char *bar = strchr(rest, '|');
            size_t len = bar ? (size_t)(bar - rest) : strlen(rest);
            if (len >= TABLE_NAME)
                len = TABLE_NAME - 1;
            memcpy(t->names[i], rest, len);
            t->names[i][len] = 0;
            if (!bar) {
                for (int j = i + 1; j < 4; j++)
                    t->names[j][0] = 0;
                break;
            }
            rest = bar + 1;
        }
    } else if (!strcmp(word, "deal") || !strcmp(word, "hand")) {
        bool staged = word[0] == 'd';
        /* our packet has landed: whatever is still in the air gives way to the cards */
        if (t->backs_until > t->now)
            t->backs_until = t->now;
        if (!staged) {
            /* a snapshot: no deal is in progress */
            t->back_stack_count = 0;
            for (int i = 0; i < t->hand_count; i++)
                t->cards[t->hand[i]].state = CARD_NONE;
            t->hand_count = 0;
        }
        int n = 0;
        while ((word = strtok_r(NULL, " ", &save))) {
            int card = table_card_index(word);
            if (card < 0) {
                nm_log("table: not a card: %s", word);
                continue;
            }
            add_to_hand(t, card, staged ? t->now + n * t->stagger_ms / 1000.0 : t->now);
            n++;
        }
        arrange_hand(t, staged ? 0.4f : 0);
    } else if (!strcmp(word, "order")) {
        int ordered[TABLE_MAX_HAND], n = 0;
        while ((word = strtok_r(NULL, " ", &save))) {
            int card = table_card_index(word);
            for (int i = 0; card >= 0 && i < t->hand_count; i++) {
                if (t->hand[i] == card && n < TABLE_MAX_HAND) {
                    ordered[n++] = card;
                    break;
                }
            }
        }
        /* Anything the list missed keeps its place at the end, so a late command can't lose a card. */
        for (int i = 0; i < t->hand_count; i++) {
            bool seen = false;
            for (int j = 0; j < n; j++)
                seen = seen || ordered[j] == t->hand[i];
            if (!seen && n < TABLE_MAX_HAND)
                ordered[n++] = t->hand[i];
        }
        memcpy(t->hand, ordered, (size_t)n * sizeof *ordered);
        arrange_hand(t, 0.25f);
    } else if (!strcmp(word, "legal")) {
        memset(t->legal, 0, sizeof t->legal);
        while ((word = strtok_r(NULL, " ", &save))) {
            int card = table_card_index(word);
            if (card >= 0)
                t->legal[card] = true;
        }
        for (int i = 0; i < t->hand_count; i++) {
            TableCard *c = &t->cards[t->hand[i]];
            if (c->armed && !t->legal[t->hand[i]])
                c->armed = false;
        }
        if (t->drag_card >= 0 && !t->legal[t->drag_card]) {
            t->drag_card = -1;
            t->dragging = false;
        }
        /* Always: the lift follows what's legal. */
        arrange_hand(t, 0.18f);
    } else if (!strcmp(word, "play") || !strcmp(word, "place")) {
        bool immediate = word[1] == 'l' && word[2] == 'a' && word[3] == 'c';
        char *seat_word = strtok_r(NULL, " ", &save);
        char *card_word = strtok_r(NULL, " ", &save);
        int seat = seat_word ? atoi(seat_word) : -1;
        int card = card_word ? table_card_index(card_word) : -1;
        if (seat < 0 || seat > 3 || card < 0)
            nm_log("table: bad command: %s", text);
        else
            cmd_play(t, seat, card, immediate);
    } else if (!strcmp(word, "active")) {
        char *seat = strtok_r(NULL, " ", &save);
        t->active = seat ? atoi(seat) : -1;
    } else if (!strcmp(word, "trick")) {
        char *seat_word = strtok_r(NULL, " ", &save);
        int winner = seat_word ? atoi(seat_word) : -1;
        if (winner < 0 || winner > 3) {
            for (int i = 0; i < t->trick_count; i++)
                t->cards[t->trick[i]].state = CARD_NONE;
            t->trick_count = 0;
            t->pending_winner = -1;
        } else {
            float seconds = t->still ? 0 : 0.18f;
            for (int i = 0; i < t->trick_count; i++) {
                TableCard *c = &t->cards[t->trick[i]];
                if (c->seat == winner) {
                    anim_to(&c->glow, 1, t->now, 0, seconds, ANIM_QUAD_OUT);
                    anim_to(&c->scale, t->layout.table_card_scale * 1.08f, t->now, 0, seconds, ANIM_BACK_OUT);
                }
            }
            t->pending_winner = winner;
            t->reveal_at = t->now + t->reveal_ms / 1000.0;
        }
    } else if (!strcmp(word, "clear")) {
        for (int i = 0; i < TABLE_DECK; i++)
            if (t->cards[i].state == CARD_TRICK || t->cards[i].state == CARD_COLLECT)
                t->cards[i].state = CARD_NONE;
        t->trick_count = 0;
        t->pending_winner = -1;
    } else if (!strcmp(word, "pacing")) {
        char *a = strtok_r(NULL, " ", &save), *b = strtok_r(NULL, " ", &save), *c = strtok_r(NULL, " ", &save),
             *d = strtok_r(NULL, " ", &save);
        if (a && b && c && d) {
            t->travel_ms = atoi(a);
            t->reveal_ms = atoi(b);
            t->collect_ms = atoi(c);
            t->stagger_ms = atoi(d);
        }
    } else if (!strcmp(word, "cutout")) {
        char *top = strtok_r(NULL, " ", &save), *side = strtok_r(NULL, " ", &save);
        t->top = top ? fmaxf(0, (float)atof(top)) : 0;
        t->side = side ? fmaxf(0, (float)atof(side)) : 0;
        relayout(t);
    } else if (!strcmp(word, "motion")) {
        char *on = strtok_r(NULL, " ", &save);
        t->still = on && atoi(on) == 0;
    } else if (!strcmp(word, "dump")) {
        dump(t);
    } else if (strcmp(word, "sound") && strcmp(word, "mute")) {
        nm_log("table: unknown command: %s", text);
    }
}

void table_update(Table *t, double now)
{
    t->now = now;
    for (int i = 0; i < t->hand_count; i++) {
        TableCard *c = &t->cards[t->hand[i]];
        if (c->state == CARD_DEALING && now >= c->show_at)
            c->state = CARD_HAND;
    }
    if (t->pending_winner >= 0 && now >= t->reveal_at) {
        int winner = t->pending_winner;
        t->pending_winner = -1;
        start_collect(t, winner);
    }
    for (int i = 0; i < TABLE_DECK; i++)
        if (t->cards[i].state == CARD_COLLECT && now >= t->cards[i].gone_at)
            t->cards[i].state = CARD_NONE;
}

bool table_busy(const Table *t, double now)
{
    if (t->dragging)
        return true;
    if (t->pending_winner >= 0)
        return true;
    if (now >= t->backs_at && now <= t->backs_until)
        return true;
    for (int i = 0; i < TABLE_DECK; i++) {
        const TableCard *c = &t->cards[i];
        if (c->state == CARD_NONE)
            continue;
        if (c->state == CARD_DEALING || c->state == CARD_COLLECT)
            return true;
        if (c->state == CARD_TRICK && c->flight_end > c->flight_start && now < c->flight_end + LAND_SECONDS)
            return true;
        const AnimTween *tweens[] = {&c->x, &c->y, &c->z, &c->rx, &c->rz, &c->scale, &c->glow};
        for (size_t j = 0; j < sizeof tweens / sizeof *tweens; j++)
            if (!anim_done(tweens[j], now))
                return true;
    }
    return false;
}

bool table_pose(const Table *t, int card, TablePose *pose)
{
    const TableCard *c = &t->cards[card];
    if (c->state == CARD_NONE || (c->state == CARD_DEALING && t->now < c->show_at))
        return false;
    pose->position = v3(anim_value(&c->x, t->now), anim_value(&c->y, t->now), anim_value(&c->z, t->now));
    pose->rx = anim_value(&c->rx, t->now);
    pose->rz = anim_value(&c->rz, t->now);
    pose->scale = anim_value(&c->scale, t->now);
    pose->glow = anim_value(&c->glow, t->now);
    /* A played card arcs up over the table and gives a little as it lands. */
    if (c->state == CARD_TRICK && c->flight_end > c->flight_start) {
        if (t->now < c->flight_end) {
            float along = (float)((t->now - c->flight_start) / (c->flight_end - c->flight_start));
            pose->position.y += sinf(along * NM_PI) * FLIGHT_ARC;
        } else if (t->now < c->flight_end + LAND_SECONDS) {
            float landed = (float)((t->now - c->flight_end) / LAND_SECONDS);
            pose->scale *= 1 - LAND_SQUASH * sinf(landed * NM_PI);
        }
    }
    return true;
}

/* A unit quad to world space: scale, then Three.js's XYZ Euler order (rz first, then rx). */
static void card_world(const TablePose *pose, float width, float height, float out[16])
{
    float cx = cosf(pose->rx), sx = sinf(pose->rx), cz = cosf(pose->rz), sz = sinf(pose->rz);
    float w = width * pose->scale, h = height * pose->scale;
    /* Columns: the quad's x axis, y axis, normal, position. */
    float m[16] = {
        cz * w, cx * sz * w, sx * sz * w, 0,
        -sz * h, cx * cz * h, sx * cz * h, 0,
        0, -sx, cx, 0,
        pose->position.x, pose->position.y, pose->position.z, 1,
    };
    memcpy(out, m, sizeof m);
}

mat4 table_card_matrix(const Table *t, const TablePose *pose, float width, float height)
{
    mat4 world;
    card_world(pose, width, height, world.m);
    return m4_mul(t->view_proj, world);
}

#define LIGHT_SLOPE (2.5f / 15.0f)  /* Lighting.ts's light sits at (0, 15, 2.5) */

static vec3 cast_point(vec3 p, float plane_y)
{
    return v3(p.x, plane_y, p.z - (p.y - plane_y) * LIGHT_SLOPE);
}

/* A direction has no height of its own to lose, only the slant the light gives it. */
static vec3 cast_vector(vec3 v)
{
    return v3(v.x, 0, v.z - v.y * LIGHT_SLOPE);
}

/* A shadow's corner, measured where it shows: the part further up lies hidden under its card. */
static vec3 shadow_corner(const TablePose *pose, float plane_y, vec3 *x, vec3 *y)
{
    float m[16];
    card_world(pose, CARD_W, CARD_H, m);
    *x = cast_vector(v3(m[0], m[1], m[2]));
    *y = cast_vector(v3(m[4], m[5], m[6]));
    return v3_sub(cast_point(pose->position, plane_y), v3_add(v3_scale(*x, 0.5f), v3_scale(*y, 0.5f)));
}

TableShadow table_card_shadow(const Table *t, const TablePose *pose, const TablePose *covering, bool in_fan, float softness)
{
    vec3 x, y;
    vec3 corner = shadow_corner(pose, t->layout.shadow_y, &x, &y);
    /* The cards of a fan turn apart, which would open a wedge between their shadows. Upright sides meet exactly. */
    if (in_fan) {
        float h = CARD_H * pose->scale;
        y = cast_vector(v3(0, cosf(pose->rx) * h, sinf(pose->rx) * h));
    }
    float full_w = v3_len(x), height = v3_len(y), width = full_w;
    vec3 across = v3_scale(x, 1 / full_w), along = v3_scale(y, 1 / height);

    if (covering) {
        vec3 nx, ny;
        vec3 gap = v3_sub(shadow_corner(covering, t->layout.shadow_y, &nx, &ny), corner);
        /* How far along the bottom edge the next card's upright side comes. */
        float reach = (gap.x * along.z - gap.z * along.x) / (across.x * along.z - across.z * along.x);
        /* A card flying in can be anywhere, and then it isn't covering this one. The little extra closes the
         * seam: two soft edges overlapped by this much add up to about one solid shadow. */
        if (reach > 0 && reach < full_w) {
            width = reach + softness * 0.56f;
            if (width > full_w)
                width = full_w;
        }
    }

    vec3 centre = v3_add(corner, v3_add(v3_scale(across, width * 0.5f), v3_scale(along, height * 0.5f)));
    float w = width + softness * 2, h = height + softness * 2;
    mat4 world = {{across.x * w, 0, across.z * w, 0, along.x * h, 0, along.z * h, 0, 0, 1, 0, 0,
                   centre.x, centre.y, centre.z, 1}};
    return (TableShadow){m4_mul(t->view_proj, world), width * 0.5f, height * 0.5f};
}

TablePoint table_project(const Table *t, vec3 p)
{
    const float *m = t->view_proj.m;
    float x = m[0] * p.x + m[4] * p.y + m[8] * p.z + m[12];
    float y = m[1] * p.x + m[5] * p.y + m[9] * p.z + m[13];
    float w = m[3] * p.x + m[7] * p.y + m[11] * p.z + m[15];
    return (TablePoint){(x / w * 0.5f + 0.5f) * t->view_w, (y / w * 0.5f + 0.5f) * t->view_h};
}

void table_card_corners(const Table *t, const TablePose *pose, TablePoint out[4])
{
    float m[16];
    card_world(pose, CARD_W, CARD_H, m);
    static const float corners[4][2] = {{-0.5f, -0.5f}, {0.5f, -0.5f}, {0.5f, 0.5f}, {-0.5f, 0.5f}};
    for (int i = 0; i < 4; i++) {
        float a = corners[i][0], b = corners[i][1];
        out[i] = table_project(t, v3(m[0] * a + m[4] * b + m[12], m[1] * a + m[5] * b + m[13], m[2] * a + m[6] * b + m[14]));
    }
}

static bool inside(const TablePoint q[4], float x, float y)
{
    int sign = 0;
    for (int i = 0; i < 4; i++) {
        TablePoint a = q[i], b = q[(i + 1) % 4];
        float cross = (b.x - a.x) * (y - a.y) - (b.y - a.y) * (x - a.x);
        int s = cross > 0 ? 1 : cross < 0 ? -1 : 0;
        if (s && sign && s != sign)
            return false;
        if (s)
            sign = s;
    }
    return true;
}

/* The hand's bounds on screen, for the tap record: left, top, right, bottom. */
static void hand_bounds(const Table *t, float out[4])
{
    float b[4] = {0, 0, 0, 0};
    bool any = false;
    for (int i = 0; i < t->hand_count; i++) {
        TablePose pose;
        if (!table_pose(t, t->hand[i], &pose))
            continue;
        TablePoint q[4];
        table_card_corners(t, &pose, q);
        for (int k = 0; k < 4; k++) {
            if (!any || q[k].x < b[0]) b[0] = q[k].x;
            if (!any || q[k].y < b[1]) b[1] = q[k].y;
            if (!any || q[k].x > b[2]) b[2] = q[k].x;
            if (!any || q[k].y > b[3]) b[3] = q[k].y;
            any = true;
        }
    }
    memcpy(out, b, sizeof b);
}

void table_tap(Table *t, float x, float y, bool touch)
{
    TableTap *tap = &t->last_tap;
    *tap = (TableTap){.at = t->now, .x = x, .y = y, .result = TABLE_TAP_FELT, .card = -1};
    hand_bounds(t, tap->fan);
    t->taps++;
    /* Later cards in the fan lie on top, so they take the tap first. */
    for (int i = t->hand_count - 1; i >= 0; i--) {
        int card = t->hand[i];
        TablePose pose;
        if (!table_pose(t, card, &pose))
            continue;
        TablePoint q[4];
        table_card_corners(t, &pose, q);
        if (!inside(q, x, y))
            continue;
        TableCard *c = &t->cards[card];
        tap->card = card;
        if (!t->legal[card]) {
            /* An unplayable card under the finger shouldn't leave another raised. */
            tap->result = TABLE_TAP_UNPLAYABLE;
            if (t->on_unplayable) {
                char name[16];
                table_card_name(card, name);
                t->on_unplayable(t->user, name);
            }
            return;
        }
        if (touch && !c->armed) {
            for (int j = 0; j < t->hand_count; j++)
                t->cards[t->hand[j]].armed = false;
            c->armed = true;
            arrange_hand(t, 0.15f);
            tap->result = TABLE_TAP_RAISED;
            if (t->on_raise) {
                char name[16];
                table_card_name(card, name);
                t->on_raise(t->user, name);
            }
            return;
        }
        char name[16];
        table_card_name(card, name);
        c->armed = false;
        tap->result = TABLE_TAP_PLAYED;
        if (t->on_play)
            t->on_play(t->user, name);
        return;
    }
    /* A tap on the felt puts a raised card back. */
    bool moved = false;
    for (int j = 0; j < t->hand_count; j++) {
        moved = moved || t->cards[t->hand[j]].armed;
        t->cards[t->hand[j]].armed = false;
    }
    if (moved) {
        tap->result = TABLE_TAP_LOWERED;
        arrange_hand(t, 0.15f);
    }
}

/* Minimum upward drag distance (in CSS pixels) to commit a card play. */
#define DRAG_PLAY_LIFT_CSS 56.0f

static int hit_hand_card(const Table *t, float x, float y)
{
    for (int i = t->hand_count - 1; i >= 0; i--) {
        int card = t->hand[i];
        TablePose pose;
        if (!table_pose(t, card, &pose))
            continue;
        TablePoint q[4];
        table_card_corners(t, &pose, q);
        if (inside(q, x, y))
            return card;
    }
    return -1;
}

void table_pointer_down(Table *t, int id, float x, float y)
{
    if (t->drag_card >= 0)
        return;
    int card = hit_hand_card(t, x, y);
    if (card < 0 || !t->legal[card] || t->cards[card].state != CARD_HAND)
        return;
    t->drag_card = card;
    t->drag_pointer = id;
    t->drag_x0 = x;
    t->drag_y0 = y;
    t->dragging = false;
}

void table_pointer_move(Table *t, int id, float x, float y, float slop_px)
{
    if (t->drag_card < 0 || t->drag_pointer != id)
        return;
    int card = t->drag_card;
    if (!t->legal[card] || t->cards[card].state != CARD_HAND) {
        t->drag_card = -1;
        t->dragging = false;
        arrange_hand(t, 0.15f);
        return;
    }
    float dx = x - t->drag_x0, dy = y - t->drag_y0;
    if (!t->dragging) {
        if (dx * dx + dy * dy <= slop_px * slop_px || dy >= -slop_px * 0.4f)
            return;
        t->dragging = true;
        for (int j = 0; j < t->hand_count; j++)
            t->cards[t->hand[j]].armed = false;
        arrange_hand(t, 0.12f);
    }
    float density = t->css_w > 0 ? t->view_w / t->css_w : 1.0f;
    TablePoint css = {x / density, y / density};
    vec3 p = screen_on_plane(t, css, HAND_Y + 0.35f);
    float rx = face_camera_rx(t, p);
    move_card(&t->cards[card], p, rx, 0, t->layout.hand_card_scale * 1.04f, t->now, 0, 0);
}

bool table_pointer_up(Table *t, int id, float x, float y)
{
    if (t->drag_card < 0 || t->drag_pointer != id)
        return false;
    int card = t->drag_card;
    bool was_dragging = t->dragging;
    float y0 = t->drag_y0;
    t->drag_card = -1;
    t->dragging = false;
    if (!was_dragging)
        return false;
    float density = t->css_w > 0 ? t->view_w / t->css_w : 1.0f;
    float lift_css = (y0 - y) / density;
    float fan[4];
    hand_bounds(t, fan);
    bool above_fan = fan[3] > fan[1] && y < fan[1] - 12.0f * density;
    if (t->legal[card] && t->cards[card].state == CARD_HAND && (lift_css >= DRAG_PLAY_LIFT_CSS || above_fan)) {
        TableTap *tap = &t->last_tap;
        *tap = (TableTap){.at = t->now, .x = x, .y = y, .result = TABLE_TAP_PLAYED, .card = card};
        memcpy(tap->fan, fan, sizeof fan);
        t->taps++;
        for (int j = 0; j < t->hand_count; j++)
            t->cards[t->hand[j]].armed = false;
        char name[16];
        table_card_name(card, name);
        if (t->on_play)
            t->on_play(t->user, name);
        return true;
    }
    arrange_hand(t, 0.16f);
    return false;
}

void table_pointer_cancel(Table *t, int id)
{
    if (t->drag_card < 0 || t->drag_pointer != id)
        return;
    bool was_dragging = t->dragging;
    t->drag_card = -1;
    t->dragging = false;
    if (was_dragging)
        arrange_hand(t, 0.16f);
}
