// Rounded Warp Cursor: a cursor shader for Ghostty (1.4 or later).
//
// Combines two existing shaders, minus the parts that only suit dark themes:
//   - Lantern Cursor (AlexArrufat/ghostty-lantern-cursor, MIT): the rounded
//     block cursor, including rounded corners on the warp trail itself (the
//     trail is the warp quad eroded by the corner radius, dilated back, so
//     its racing leading corners are round instead of spiky). The lantern's
//     glow / lantern-light / embers are dropped:
//     on a light theme such as Modus Operandi (white background, black
//     cursor) a dark halo would just muddy the text around the cursor.
//   - warp_cursor.glsl: the warp trail. On a jump the cursor does not glide
//     as a solid cell; the far (leading) corners of the trail race ahead
//     while the trailing corners lag, so the cursor smears like elastic
//     into its new cell. Each corner eases separately (EaseOutCirc).
//
// What is kept from Lantern is only its shape/platform machinery: rounded
// corners via a signed-distance rounded box (sdRoundBox) in pixel space,
// macOS/Display-P3 colour conversion, and clearing the square cursor's
// corners back to the background beside the cursor. There is no slide, no
// glow, no lantern light and no embers, so the cost on a light theme is
// just: rounded corners at rest + a translucent smear on long jumps.
//
// Trail colour note (light theme): the trail is drawn in the cursor colour
// (black for Modus Operandi) at WARP_OPACITY, fading toward the tail, so
// text under the smear stays readable. Set WARP_OPACITY = 1.0 and
// WARP_FADE = false for the original solid warp look.
//
// Written for the macOS defaults of Lantern Cursor: Y_UP = false,
// LINEAR_BLENDING = false, DISPLAY_P3 = true. On Linux set them to
// true / true / false (see the constants below).
//
// SPDX-License-Identifier: MIT (Lantern-derived parts)

// ==== Settings ===============================================================

// Platform (Lantern defaults for macOS; flip for Linux).
const bool Y_UP = false;            // false on macOS, true on Linux
const bool LINEAR_BLENDING = false; // false: macOS default; true: Linux default
const bool DISPLAY_P3 = true;       // true on macOS; false on Linux

// ---- Shape (Lantern) ---------------------------------------------------------
const float CURSOR_ROUNDING = 0.2; // corner radius, in characters (0: square)

// ---- Warp trail (warp_cursor.glsl) -------------------------------------------
const bool WARP_ENABLED = true;
const float WARP_DURATION = 0.2;        // seconds for trailing corners to arrive
const float WARP_TRAIL_SIZE = 0.8;      // 0: all corners together; 1: leading corners jump instantly
const float WARP_MIN_DISTANCE = 1.5;    // min jump to show a trail, in cell heights
const float WARP_THICKNESS_Y = 1.0;     // trail height as fraction of cursor height
const float WARP_THICKNESS_X = 0.9;     // trail width  as fraction of cursor width
const float WARP_OPACITY = 0.6;         // trail opacity (light theme: < 1 keeps text readable)
const bool  WARP_FADE = true;           // fade the trail toward its tail
const float WARP_FADE_EXPONENT = 2.0;   // fade falloff along the trail
const bool  SKIP_REDRAW = true;         // no warp into/out of the top-left cell (clear/redraw)

// --- Platform (from Lantern Cursor) ------------------------------------------

vec2 fromPlatform(vec2 p) {
    return Y_UP ? vec2(p.x, iResolution.y - p.y) : p;
}

vec4 cursorRect(vec4 c) {
    return Y_UP ? vec4(c.x, iResolution.y - c.y + c.w, c.zw) : c;
}

vec3 sRGBEncode(vec3 c) {
    c = max(c, 0.0);
    return mix(c * 12.92, 1.055 * pow(c, vec3(1.0 / 2.4)) - 0.055, step(0.0031308, c));
}
vec3 sRGBDecode(vec3 c) {
    c = max(c, 0.0);
    return mix(c / 12.92, pow((c + 0.055) / 1.055, vec3(2.4)), step(0.04045, c));
}
const mat3 P3_TO_SRGB = mat3(1.2249, -0.0420, -0.0197, -0.2247, 1.0419, -0.0786, 0.0, 0.0, 1.0979);
const mat3 SRGB_TO_P3 = mat3(0.8225, 0.0332, 0.0171, 0.1774, 0.9669, 0.0724, 0.0, 0.0, 0.9108);

vec3 fromScreen(vec3 c) {
    if (!LINEAR_BLENDING && !DISPLAY_P3) return c;
    vec3 lin = LINEAR_BLENDING ? c : sRGBDecode(c);
    return sRGBEncode(DISPLAY_P3 ? P3_TO_SRGB * lin : lin);
}
vec3 toScreen(vec3 c) {
    if (!LINEAR_BLENDING && !DISPLAY_P3) return c;
    vec3 lin = sRGBDecode(c);
    if (DISPLAY_P3) lin = SRGB_TO_P3 * lin;
    return LINEAR_BLENDING ? max(lin, 0.0) : sRGBEncode(lin);
}

vec3 screenAt(vec2 p) {
    return fromScreen(texture(iChannel0, fromPlatform(p) / iResolution.xy).rgb);
}

// --- Cursor geometry (from Lantern Cursor) ------------------------------------

// Center of a cursor given as (x, y, width, height), y down in working space.
vec2 cursorCenter(vec4 c) {
    return c.xy + vec2(c.z, -c.w) * 0.5;
}

// Cell size from the cursor's shape: block = one cell, bar thin, underline short.
vec2 cellSize(vec4 c) {
    const float CELL_ASPECT = 0.55;
    bool is_bar = c.z < c.w * 0.3;
    bool is_underline = c.w < c.z * 0.6;
    return vec2(is_bar ? c.w * CELL_ASPECT : c.z, is_underline ? c.z / CELL_ASPECT : c.w);
}

vec2 cellTopLeft(vec2 center, vec2 half_size, vec2 cell) {
    return vec2(center.x - half_size.x, center.y + half_size.y - cell.y);
}

// Whether a cell is the top-left one (window padding unknown: allow 1.5 cells).
bool atCorner(vec2 top_left, vec2 cell) {
    return all(lessThan(top_left, 1.5 * cell));
}

vec2 topLeftPixel(vec2 c, vec2 h) {
    return floor(c - h) + 0.5;
}

// --- Distances to shapes -------------------------------------------------------
// Signed distance to a box centred at the origin (negative inside), after
// Inigo Quilez. sdRoundBox is Lantern's rounded-corner cursor shape.
float sdBox(vec2 p, vec2 h) {
    vec2 q = abs(p) - h;
    return length(max(q, 0.0)) + min(max(q.x, q.y), 0.0);
}

float sdRoundBox(vec2 p, vec2 h, float r) {
    return sdBox(p, h - r) - r;
}

// Corner radius: CURSOR_ROUNDING, at most half the thickness (bar/underline -> pill).
float cornerRadius(vec2 h, vec2 cell) {
    return min(CURSOR_ROUNDING * cell.x, min(h.x, h.y));
}

// Signed distance to a convex quad (from warp_cursor.glsl, after Quilez).
float segDist(in vec2 p, in vec2 a, in vec2 b, inout float s, float d) {
    vec2 e = b - a;
    vec2 w = p - a;
    vec2 proj = a + e * clamp(dot(w, e) / dot(e, e), 0.0, 1.0);
    float segd = dot(p - proj, p - proj);
    d = min(d, segd);

    float c0 = step(0.0, p.y - a.y);
    float c1 = 1.0 - step(0.0, p.y - b.y);
    float c2 = 1.0 - step(0.0, e.x * w.y - e.y * w.x);
    float allCond = c0 * c1 * c2;
    float noneCond = (1.0 - c0) * (1.0 - c1) * (1.0 - c2);
    float flip = mix(1.0, -1.0, step(0.5, allCond + noneCond));
    s *= flip;
    return d;
}

float getSdfConvexQuad(in vec2 p, in vec2 v1, in vec2 v2, in vec2 v3, in vec2 v4) {
    float s = 1.0;
    float d = dot(p - v1, p - v1);
    d = segDist(p, v1, v2, s, d);
    d = segDist(p, v2, v3, s, d);
    d = segDist(p, v3, v4, s, d);
    d = segDist(p, v4, v1, s, d);
    return s * sqrt(d);
}

// Corner of the quad eroded by r: where the two edge lines meeting at v,
// each moved inward by r, cross. prev/next are the vertices on either side.
vec2 erodedCorner(vec2 prev, vec2 v, vec2 next, vec2 center, float r) {
    vec2 e1 = v - prev;
    vec2 e2 = next - v;
    vec2 n1 = normalize(vec2(-e1.y, e1.x));
    if (dot(n1, center - (prev + v) * 0.5) < 0.0) n1 = -n1;
    vec2 n2 = normalize(vec2(-e2.y, e2.x));
    if (dot(n2, center - (v + next) * 0.5) < 0.0) n2 = -n2;
    float d1 = dot(n1, prev) + r;
    float d2 = dot(n2, v) + r;
    float det = n1.x * n2.y - n2.x * n1.y;
    if (abs(det) < 1e-4) return v - normalize(n1 + n2) * r;
    return vec2((d1 * n2.y - d2 * n1.y) / det,
                (n1.x * d2 - n2.x * d1) / det);
}

// Signed distance to the quad with corners rounded by r (Lantern's
// sdRoundBox, generalised from a box to the warp's convex quad): erode the
// quad by r, dilate it back. The sharp racing corners of the trail take
// the cursor's rounding instead of spiking.
float getSdfRoundedConvexQuad(in vec2 p, in vec2 v1, in vec2 v2, in vec2 v3, in vec2 v4, in float r) {
    if (r <= 0.0) return getSdfConvexQuad(p, v1, v2, v3, v4);
    vec2 center = (v1 + v2 + v3 + v4) * 0.25;
    vec2 e1 = erodedCorner(v4, v1, v2, center, r);
    vec2 e2 = erodedCorner(v1, v2, v3, center, r);
    vec2 e3 = erodedCorner(v2, v3, v4, center, r);
    vec2 e4 = erodedCorner(v3, v4, v1, center, r);
    return getSdfConvexQuad(p, e1, e2, e3, e4) - r;
}

// --- Warp easing (from warp_cursor.glsl) ---------------------------------------

float easeOutCirc(float x) {
    return sqrt(1.0 - pow(x - 1.0, 2.0));
}

// Duration for a corner from its alignment with the move direction:
// > 0.5 leading, ~0 side, <= -0.5 trailing.
float getDurationFromDot(float dot_val, float durLead, float durSide, float durTrail) {
    float isLead = step(0.5, dot_val);
    float isSide = step(-0.5, dot_val) * (1.0 - isLead);
    float duration = mix(durTrail, durSide, isSide);
    return mix(duration, durLead, isLead);
}

// --- Background beside the cursor (simplified Lantern) --------------------------
// What is right beside the cursor on pixel p's row; the background to clear
// the square cursor's (rounded-off) corners back to. Falls back to the
// terminal background where the two sides disagree (e.g. a coloured cell).

vec3 backgroundBeside(vec2 p, vec2 center, vec2 half_size) {
    float left_x = center.x - half_size.x - 0.5;
    float right_x = center.x + half_size.x + 0.5;
    vec3 left = screenAt(vec2(left_x, p.y));
    vec3 right = screenAt(vec2(right_x, p.y));
    if (distance(left, right) < 0.05) return right;
    if (distance(right, screenAt(vec2(right_x, center.y))) < 0.05) return right;
    if (distance(left, screenAt(vec2(left_x, center.y))) < 0.05) return left;
    return iBackgroundColor;
}

// How much a colour is the cursor's own (0..1).
float cursorColored(vec3 c, vec3 color) {
    return 1.0 - smoothstep(0.05, 0.2, distance(c, color));
}

// How opaque Ghostty draws the cursor (cursor-opacity), from a corner pixel.
float cursorOpacity(vec2 center, vec2 half_size, vec3 color) {
    vec2 top_left = topLeftPixel(center, half_size);
    vec2 span = 2.0 * (center - top_left);
    for (int i = 0; i < 4; i++) {
        vec2 corner = top_left + span * vec2(i & 1, i >> 1);
        vec3 bg = backgroundBeside(corner, center, half_size);
        vec3 axis = color - bg;
        float len2 = dot(axis, axis);
        if (len2 < 0.01) continue;
        vec3 seen = screenAt(corner);
        float alpha = clamp(dot(seen - bg, axis) / len2, 0.0, 1.0);
        if (alpha > 0.1 && distance(seen, mix(bg, color, alpha)) < 0.05) return alpha;
    }
    return 1.0;
}

// --- Hollow outline (from Lantern Cursor) ---------------------------------------

float outlineWidth(vec2 center, vec2 half_size, vec3 color) {
    vec2 top = vec2(floor(center.x) + 0.5, topLeftPixel(center, half_size).y);
    float width = 1.0;
    for (int k = 0; k < 6; k++) {
        if (cursorColored(screenAt(top + vec2(0.0, float(k))), color) < 0.5) break;
        width = float(k + 1);
    }
    return width;
}

bool onSquareOutline(vec2 p, vec2 center, vec2 half_size, float ring) {
    float dist = sdBox(p - center, half_size);
    return dist <= 0.0 && dist > -ring;
}

float outlineCoverage(float dist, float ring) {
    return clamp(0.5 - dist, 0.0, 1.0) * clamp(0.5 + dist + ring, 0.0, 1.0);
}

// --- Main ------------------------------------------------------------------------

bool mayDraw(vec2 p) {
    if (iCursorVisible == 0) return false;
    vec4 cur = cursorRect(iCurrentCursor);
    vec2 head = cursorCenter(cur);
    vec2 halfSize = cur.zw * 0.5;
    // At rest only the cursor's own pixels need rounding.
    if (all(lessThanEqual(abs(p - head), halfSize + 1.0))) return true;
    if (!WARP_ENABLED || iTime - iTimeCursorChange >= WARP_DURATION) return false;
    vec4 prev = cursorRect(iPreviousCursor);
    vec2 from = cursorCenter(prev);
    vec2 from_half = prev.zw * 0.5;
    vec2 box_min = min(head - halfSize, from - from_half) - 2.0;
    vec2 box_max = max(head + halfSize, from + from_half) + 2.0;
    return all(greaterThanEqual(p, box_min)) && all(lessThanEqual(p, box_max));
}

void drawCursor(inout vec3 fragColor, in vec2 fragCoord) {
    vec4 cur = cursorRect(iCurrentCursor);
    vec4 prev = cursorRect(iPreviousCursor);
    vec2 halfSize = cur.zw * 0.5;
    vec2 head = cursorCenter(cur);
    vec2 cell = cellSize(cur);
    vec3 color = iCurrentCursorColor.rgb;
    bool onReal = all(lessThanEqual(abs(fragCoord - head), halfSize));

    // Hollow block (unfocused split/window, or BLOCK_HOLLOW style): clear
    // the square outline and draw a rounded one, as thick. A lock glyph at
    // a password prompt is left alone (its top-left corner is empty).
    bool hollow = iCurrentCursorStyle == CURSORSTYLE_BLOCK_HOLLOW || iFocus == 0;
    if (hollow) {
        float alpha = cursorOpacity(head, halfSize, color);
        vec2 corner = topLeftPixel(head, halfSize);
        vec3 seen = mix(backgroundBeside(corner, head, halfSize), color, alpha);
        if (cursorColored(screenAt(corner), seen) < 0.5) return;
        float ring = outlineWidth(head, halfSize, seen);
        if (onSquareOutline(fragCoord, head, halfSize, ring)) {
            fragColor = backgroundBeside(fragCoord, head, halfSize);
        }
        float dist = sdRoundBox(fragCoord - head, halfSize, cornerRadius(halfSize, cell));
        fragColor = mix(fragColor, color, alpha * outlineCoverage(dist, ring));
        return;
    }

    // Warp trail: only on long jumps, and not into/out of the top-left cell.
    vec2 from = cursorCenter(prev);
    vec2 from_half = prev.zw * 0.5;
    vec2 move = head - from;
    float since = iTime - iTimeCursorChange;
    bool redraw = SKIP_REDRAW
        && atCorner(cellTopLeft(head, halfSize, cell), cell)
        || (SKIP_REDRAW && atCorner(cellTopLeft(from, from_half, cell), cell)
            && length(move) > cell.y);
    if (WARP_ENABLED && !redraw && since < WARP_DURATION
            && length(move) > cell.y * WARP_MIN_DISTANCE) {
        // Corners of the destination (top/bottom in y-down pixel space),
        // shrunk by the trail thickness factors, around each centre.
        vec2 cc_half = vec2(halfSize.x * WARP_THICKNESS_X, halfSize.y * WARP_THICKNESS_Y);
        vec2 cp_half = vec2(from_half.x * WARP_THICKNESS_X, from_half.y * WARP_THICKNESS_Y);
        vec2 cc_tl = head + vec2(-cc_half.x, -cc_half.y);
        vec2 cc_tr = head + vec2( cc_half.x, -cc_half.y);
        vec2 cc_bl = head + vec2(-cc_half.x,  cc_half.y);
        vec2 cc_br = head + vec2( cc_half.x,  cc_half.y);
        vec2 cp_tl = from + vec2(-cp_half.x, -cp_half.y);
        vec2 cp_tr = from + vec2( cp_half.x, -cp_half.y);
        vec2 cp_bl = from + vec2(-cp_half.x,  cp_half.y);
        vec2 cp_br = from + vec2( cp_half.x,  cp_half.y);

        // Per-corner durations from alignment with the move direction.
        // y-down corner vectors: tl(-1,-1) tr(1,-1) bl(-1,1) br(1,1) --
        // mirroring warp_cursor's y-up vectors consistently.
        const float durTrail = WARP_DURATION;
        const float durLead = max(WARP_DURATION * (1.0 - WARP_TRAIL_SIZE), 1e-4);
        const float durSide = (durLead + durTrail) * 0.5;
        vec2 s = sign(move);
        float dot_tl = dot(vec2(-1.0, -1.0), s);
        float dot_tr = dot(vec2( 1.0, -1.0), s);
        float dot_bl = dot(vec2(-1.0,  1.0), s);
        float dot_br = dot(vec2( 1.0,  1.0), s);
        float dur_tl = getDurationFromDot(dot_tl, durLead, durSide, durTrail);
        float dur_tr = getDurationFromDot(dot_tr, durLead, durSide, durTrail);
        float dur_bl = getDurationFromDot(dot_bl, durLead, durSide, durTrail);
        float dur_br = getDurationFromDot(dot_br, durLead, durSide, durTrail);

        // Vertical rails: on a purely horizontal move a whole edge shares
        // one duration, so H/V moves don't pulse (from warp_cursor).
        float isRight = step(0.5, s.x);
        float isLeft = step(0.5, -s.x);
        float dur_left_rail = getDurationFromDot((dot_tl + dot_bl) * 0.5, durLead, durSide, durTrail);
        float dur_right_rail = getDurationFromDot((dot_tr + dot_br) * 0.5, durLead, durSide, durTrail);
        dur_tl = mix(dur_tl, dur_left_rail, isLeft);
        dur_bl = mix(dur_bl, dur_left_rail, isLeft);
        dur_tr = mix(dur_tr, dur_right_rail, isRight);
        dur_br = mix(dur_br, dur_right_rail, isRight);

        float prog_tl = easeOutCirc(clamp(since / dur_tl, 0.0, 1.0));
        float prog_tr = easeOutCirc(clamp(since / dur_tr, 0.0, 1.0));
        float prog_bl = easeOutCirc(clamp(since / dur_bl, 0.0, 1.0));
        float prog_br = easeOutCirc(clamp(since / dur_br, 0.0, 1.0));

        vec2 v_tl = mix(cp_tl, cc_tl, prog_tl);
        vec2 v_tr = mix(cp_tr, cc_tr, prog_tr);
        vec2 v_br = mix(cp_br, cc_br, prog_br);
        vec2 v_bl = mix(cp_bl, cc_bl, prog_bl);

        // Round the trail's corners like the resting cursor's, capped a
        // little under the thinnest trail dimension so the eroded quad
        // never degenerates (a bar trail stays a sliver, not a line).
        float trailRadius = min(CURSOR_ROUNDING * cell.x,
                                0.9 * min(min(cc_half.x, cc_half.y),
                                          min(cp_half.x, cp_half.y)));
        float sdfTrail = getSdfRoundedConvexQuad(fragCoord, v_tl, v_tr, v_br, v_bl, trailRadius);

        // Draw the trail behind the real cursor: the current (square, then
        // rounded below) cell is punched out, as in warp_cursor, so the
        // cursor itself sits crisply on top of its own smear.
        if (!onReal) {
            float coverage = clamp(0.5 - sdfTrail, 0.0, 1.0);
            if (coverage > 0.0) {
                float a = WARP_OPACITY * coverage;
                if (WARP_FADE) {
                    // 0 at the tail (old cell), 1 at the head (new cell).
                    float t = clamp(dot(fragCoord - from, move)
                                    / (dot(move, move) + 1e-6), 0.0, 1.0);
                    a *= pow(t, WARP_FADE_EXPONENT);
                }
                fragColor = mix(fragColor, color, clamp(a, 0.0, 1.0));
            }
            return;
        }
        // Inside the real cursor: fall through to corner rounding below.
    }

    // Round the real cursor's corners (at rest, and as the warp's head):
    // outside the rounded shape, clear cursor-coloured pixels back to the
    // background beside the cursor, antialiased. Glyph ink and anything
    // else is left alone.
    if (onReal) {
        float dist = sdRoundBox(fragCoord - head, halfSize, cornerRadius(halfSize, cell));
        if (dist > -0.5) {
            float alpha = cursorOpacity(head, halfSize, color);
            vec3 bg = backgroundBeside(fragCoord, head, halfSize);
            fragColor = mix(fragColor, bg,
                            cursorColored(fragColor, mix(bg, color, alpha))
                            * clamp(0.5 + dist, 0.0, 1.0));
        }
    }
}

// Ghostty's entry point: one pixel of the screen. Pixels left alone are
// passed through untouched, without converting their colour there and back.
void mainImage(out vec4 fragColor, in vec2 fragCoord) {
    fragColor = texture(iChannel0, fragCoord / iResolution.xy);
    vec2 p = fromPlatform(fragCoord);
    if (!mayDraw(p)) return;
    vec3 before = fromScreen(fragColor.rgb);
    vec3 after = before;
    drawCursor(after, p);
    if (after != before) fragColor.rgb = toScreen(after);
}
